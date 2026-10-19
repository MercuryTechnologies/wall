module Wall.OutputsSpec (spec) where

import Data.Aeson (eitherDecode, encode, toJSON)
import Data.IORef (newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec

import Wall
import Wall.Fixture

data Created = Created
  { createdAdmin :: UserOutput
  , createdPost :: PostOutput
  }
  deriving stock (Show, Eq)

seedCreated :: Layout Created
seedCreated = layoutOf "created" $ do
  seeded <- seedTeam
  published <- welcome seeded
  pure (Created <$> output (seededAdmin seeded) <*> output published)

spec :: Spec
spec = do
  describe "layoutOf" $ do
    it "records the referenced bricks as roots" $
      planRoots (layoutPlan seedCreated) `shouldBe` ["b0", "b3"]

    it "has no roots for noOutput" $
      planRoots (planOf "the-wall" seedPost) `shouldBe` []

    it "encodes a layout as its plan" $
      toJSON seedCreated `shouldBe` toJSON (layoutPlan seedCreated)

  describe "runLayout" $ do
    it "returns typed values from the run" $ do
      world <- newIORef emptyWorld
      result <- runLayout exampleBricks (fixtureCapabilities world) seedCreated
      case result of
        Left failure -> expectationFailure (show failure)
        Right (created, _) -> do
          created
            `shouldBe` Created (UserOutput (UserId "u0")) (PostOutput (PostId "p0"))

    it "maps over an output" $ do
      world <- newIORef emptyWorld
      let layout = layoutOf "mapped" $ do
            admin <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            pure (userId <$> output admin)
      result <- runLayout exampleBricks (fixtureCapabilities world) layout
      fmap fst result `shouldBe` Right (UserId "u0")

  describe "runPlan" $ do
    it "reads a root of a JSON plan by id" $ do
      world <- newIORef emptyWorld
      plan <- either fail pure (eitherDecode seedBandJson)
      result <- runPlan exampleBricks (fixtureCapabilities world) plan (root @BandOutput "floyd")
      fmap fst result `shouldBe` Right (BandOutput (BandId "b0"))

    it "reports an unknown root before running anything" $ do
      world <- newIORef emptyWorld
      result <- runPlan exampleBricks (fixtureCapabilities world) (planOf "the-wall" seedPost) (root @PostOutput "nope")
      fmap fst result `shouldBe` Left (RunOutputsMismatch (OutputsUnknownRoot "nope" :| []))
      readIORef world `shouldReturn` emptyWorld

    it "reports a root of the wrong type before running anything" $ do
      world <- newIORef emptyWorld
      result <- runPlan exampleBricks (fixtureCapabilities world) (planOf "the-wall" seedPost) (root @TeamOutput "b3")
      case result of
        Left (RunOutputsMismatch (OutputsTypeMismatch "b3" _ _ :| [])) -> pure ()
        _ -> expectationFailure "expected a type mismatch"
      readIORef world `shouldReturn` emptyWorld

    it "reports a brick failure instead of values" $ do
      world <- newIORef emptyWorld
      let layout = layoutOf "failing" $ do
            only <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            seeded <- lay team (TeamInput "One Man Band") (only, only)
            pure (output seeded)
      result <- runLayout exampleBricks (fixtureCapabilities world) layout
      case result of
        Left (RunBricksFailed report) ->
          fmap planRoots (reportPartial report) `shouldBe` Just []
        _ -> expectationFailure "expected a brick failure"

  describe "plan JSON" $ do
    it "parses a plan without roots" $
      fmap planRoots (eitherDecode seedBandJson) `shouldBe` Right []

    it "round-trips roots" $
      eitherDecode (encode (layoutPlan seedCreated)) `shouldBe` Right (layoutPlan seedCreated)

  describe "loadPlan" $ do
    it "rejects a root that is not in the plan" $
      case loadPlan exampleBricks ((planOf "the-wall" seedPost) {planRoots = ["missing"]}) of
        Left errors -> errors `shouldBe` "roots: unknown brick id missing" :| []
        Right _ -> expectationFailure "expected a lint failure"

  describe "runPathsFor" $ do
    it "drops the .wall.json suffix from default artifact names" $
      runPathsFor "hello.wall.json" Nothing Nothing
        `shouldBe` RunPaths "hello.runlog.json" "hello.partial.wall.json"

    it "honours explicit paths" $
      runPathsFor "hello.wall.json" (Just "a.json") (Just "b.json")
        `shouldBe` RunPaths "a.json" "b.json"
