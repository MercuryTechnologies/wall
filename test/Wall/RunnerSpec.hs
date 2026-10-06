module Wall.RunnerSpec (spec) where

import Control.Monad (replicateM_)
import Data.Aeson (eitherDecode, object, toJSON, (.=))
import Data.IORef (newIORef, readIORef)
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
      rebond identifier update =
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
            rebond "b3" $ \laid ->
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

    it "echoes: every laid brick reaches its capabilities, so a repeated lay hits the duplicate check" $ do
      let repeated = graphOf "repeated" $ do
            replicateM_ 3 (lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies)
      length (blueprintLaid repeated) `shouldBe` 3
      (world, outcome) <- runWall (blueprintLaid repeated)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "user") (RunCauseBrick (toJSON (DuplicateEmail "roger@pinkfloyd.test"))))
      Map.keys (runCommitted outcome) `shouldBe` [BrickId "b0"]
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 1

    it "don't leave me now: ensure reuses by brick id, so one laid brick creates one user" $ do
      let ensured = graphOf "ensured" $ do
            admin <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            member <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") noDependencies
            seeded <- lay team (TeamInput "Pink Floyd") (teamDependencies admin member)
            author <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            lay post (PostInput "Echoes" "Overhead the albatross") (postDependencies author seeded)
      map laidId (blueprintLaid ensured) `shouldBe` ["b0", "b1", "b2", "b3"]
      (world, outcome) <- runWall (blueprintLaid ensured)
      runFailure outcome `shouldBe` Nothing
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldPosts finalWorld) `shouldBe` 1

    it "set the controls: a Haskell-authored fan-in hands every member to the band" $ do
      (world, outcome) <- runWall (blueprintLaid (graphOf "set-the-controls" seedBand))
      runFailure outcome `shouldBe` Nothing
      finalWorld <- readIORef world
      worldBands finalWorld
        `shouldBe` [(BandInput "Pink Floyd", map UserId ["u1", "u2", "u3", "u4"])]

    it "wish you were here: a JSON-authored fan-in runs the same as the Haskell one" $ do
      world <- newIORef emptyWorld
      value <- either fail pure (eitherDecode seedBandJson)
      report <- runBlueprint (exampleBricks world) value
      case report of
        Left errors -> expectationFailure (show errors)
        Right RunReport {reportLog} -> do
          runLogFailure reportLog `shouldBe` Nothing
          map recordId (runLogRecords reportLog)
            `shouldBe` ["steve", "syd", "roger", "rick", "nick", "floyd"]
      finalWorld <- readIORef world
      worldBands finalWorld
        `shouldBe` [(BandInput "Pink Floyd", map UserId ["u1", "u2", "u3", "u4"])]

    it "an empty list slot loads, and the brick's own validation decides" $ do
      let solo = graphOf "solo" $ do
            manager <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") noDependencies
            lay band (BandInput "Pink Floyd") (bandDependencies manager [])
      (world, outcome) <- runWall (blueprintLaid solo)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "band") (RunCauseValidation (toJSON BandHasNoMembers :| [])))
      finalWorld <- readIORef world
      worldBands finalWorld `shouldBe` []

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
