module Wall.RunnerSpec (spec) where

import Data.Aeson (object, toJSON, (.=))
import Data.IORef (IORef, newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  let runWall laids = do
        world <- newIORef emptyWorld
        let blueprint = (graphOf "the-wall" seedPost) {blueprintLaid = laids}
        case loadBlueprint (exampleBricks world) (toJSON blueprint) of
          Left errors -> fail (show errors)
          Right loaded -> do
            outcome <- runLoaded loaded
            pure (world, outcome)
      rewire identifier update =
        map
          (\laid -> if laidId laid == identifier then update laid else laid)
          (blueprintLaid (graphOf "the-wall" seedPost))
  describe "runLoaded" $ do
    it "outside the wall: runs the seed-post graph end to end" $ do
      (world, outcome) <- runWall (blueprintLaid (graphOf "the-wall" seedPost))
      runFailure outcome `shouldBe` Nothing
      runCommitted outcome
        `shouldBe` Map.fromList
          [ (BrickId "b0", toJSON (UserOutput (UserId "u0")))
          , (BrickId "b1", toJSON (UserOutput (UserId "u1")))
          , (BrickId "b2", toJSON (TeamOutput (TeamId "t0")))
          , (BrickId "b3", toJSON (PostOutput (PostId "p0")))
          ]
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldTeams finalWorld) `shouldBe` 1
      length (worldPosts finalWorld) `shouldBe` 1

    it "stop: a fault injected via capabilities fails exactly at that brick" $ do
      let faulty =
            rewire "b3" $ \laid ->
              laid
                { laidInputs =
                    object ["title" .= ("" :: Text), "body" .= ("We don't need no education" :: Text)]
                }
      (world, outcome) <- runWall faulty
      runFailure outcome
        `shouldBe` Just (RunError "b3" (BrickKey "post") (RunCauseBrick (toJSON TitleEmpty)))
      Map.lookup (BrickId "b2") (runCommitted outcome)
        `shouldBe` Just (toJSON (TeamOutput (TeamId "t0")))
      Map.lookup (BrickId "b3") (runCommitted outcome) `shouldBe` Nothing
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldTeams finalWorld) `shouldBe` 1
      worldPosts finalWorld `shouldBe` []

    it "echoes: replay dedupes same-key lays and reuses the committed output" $ do
      let doubleUser = graphOf "double-user" $ do
            _ <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            again <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            other <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") noDependencies
            lay team (TeamInput "Pink Floyd") (teamDependencies again other)
      (world, outcome) <- runWall (blueprintLaid doubleUser)
      runFailure outcome `shouldBe` Nothing
      runCommitted outcome
        `shouldBe` Map.fromList
          [ (BrickId "b0", toJSON (UserOutput (UserId "u0")))
          , (BrickId "b1", toJSON (UserOutput (UserId "u0")))
          , (BrickId "b2", toJSON (UserOutput (UserId "u1")))
          , (BrickId "b3", toJSON (TeamOutput (TeamId "t0")))
          ]
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldTeams finalWorld) `shouldBe` 1

    it "don't leave me now: conflicting inputs under one unique key fail loudly" $ do
      let clashing = graphOf "clashing" $ do
            _ <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            _ <- lay user (UserInput "David Gilmour" "roger@pinkfloyd.test") noDependencies
            pure ()
      (world, outcome) <- runWall (blueprintLaid clashing)
      runFailure outcome
        `shouldBe` Just
          ( RunError
              "b1"
              (BrickKey "user")
              ( RunCauseUniqueConflict
                  (UniqueKey "email:roger@pinkfloyd.test")
                  (BrickId "b0")
                  (toJSON (UserInput "Roger Waters" "roger@pinkfloyd.test"))
                  (toJSON (UserInput "David Gilmour" "roger@pinkfloyd.test"))
              )
          )
      Map.keys (runCommitted outcome) `shouldBe` [BrickId "b0"]
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 1

    it "the thin ice: brick validation fails before any capabilities mutation" $ do
      let solo = graphOf "solo" $ do
            only <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") noDependencies
            _ <- lay team (TeamInput "One Man Band") (teamDependencies only only)
            pure ()
      (world, outcome) <- runWall (blueprintLaid solo)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "team") (RunCauseValidation (toJSON TeamNeedsTwoPeople :| [])))
      Map.keys (runCommitted outcome) `shouldBe` [BrickId "b0"]
      finalWorld <- readIORef world
      worldTeams finalWorld `shouldBe` []
