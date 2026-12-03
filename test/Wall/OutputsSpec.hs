module Wall.OutputsSpec (spec) where

import Data.Aeson (Value (Object), eitherDecode, encode, toJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef (newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

import Wall
import Wall.Fixture

data Created = Created
  { createdAdmin :: UserOutput
  , createdPost :: PostOutput
  }
  deriving stock (Show, Eq)

seedCreated :: Layout Created
seedCreated = layoutWith "created" $ do
  seeded <- seedTeam
  published <- welcome seeded
  pure (Created <$> output (seededAdmin seeded) <*> output published)

spec :: Spec
spec = do
  describe "layoutWith" $ do
    it "encodes a layout as its plan" $
      toJSON seedCreated `shouldBe` toJSON (layoutPlan seedCreated)

  describe "layoutOf" $ do
    it "returns the bare output of a bare reference" $ do
      world <- newIORef emptyWorld
      result <- runLayout demoRegistry (demoMasons (worldMasons world)) (layoutOf "the-wall" seedPost)
      fmap fst result `shouldBe` Right (PostOutput (PostId "p0"))

  describe "runLayout" $ do
    it "returns typed values from the run" $ do
      world <- newIORef emptyWorld
      result <- runLayout demoRegistry (demoMasons (worldMasons world)) seedCreated
      case result of
        Left failure -> expectationFailure (show failure)
        Right (created, _) -> do
          created
            `shouldBe` Created (UserOutput (UserId "u0")) (PostOutput (PostId "p0"))

    it "runLayoutFor @App matches runLayout with its registry and masons" $ do
      explicit <- newIORef emptyWorld
      shorthand <- newIORef emptyWorld
      expected <- runLayout demoRegistry (demoMasons (worldMasons explicit)) seedCreated
      actual <- runLayoutFor @Demo (worldMasons shorthand) seedCreated
      fmap fst actual `shouldBe` fmap fst expected
      finalShorthand <- readIORef shorthand
      finalExplicit <- readIORef explicit
      finalShorthand `shouldBe` finalExplicit

    it "maps over an output" $ do
      world <- newIORef emptyWorld
      let layout = layoutWith "mapped" $ do
            admin <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            pure (userId <$> output admin)
      result <- runLayout demoRegistry (demoMasons (worldMasons world)) layout
      fmap fst result `shouldBe` Right (UserId "u0")

  describe "runPlan" $ do
    it "runPlanFor @App matches runPlan with its registry and masons" $ do
      explicit <- newIORef emptyWorld
      shorthand <- newIORef emptyWorld
      plan <- either fail pure (eitherDecode seedBandJson)
      expected <- runPlan demoRegistry (demoMasons (worldMasons explicit)) plan
      actual <- runPlanFor @Demo (worldMasons shorthand) plan
      fmap (map recordId . runLogRecords . reportLog) actual `shouldBe` fmap (map recordId . runLogRecords . reportLog) expected
      finalShorthand <- readIORef shorthand
      finalExplicit <- readIORef explicit
      finalShorthand `shouldBe` finalExplicit

    it "reports an output of the wrong type before running anything" $ do
      world <- newIORef emptyWorld
      let mismatched = Layout (layoutPlan (layoutOf "the-wall" seedPost)) (output (unsafeReference (BrickId "b3") :: BrickReference Unscoped TeamOutput))
      result <- runLayout demoRegistry (demoMasons (worldMasons world)) mismatched
      case result of
        Left (RunOutputsMismatch (OutputsTypeMismatch (BrickId "b3") _ _ :| [])) -> pure ()
        _ -> expectationFailure "expected a type mismatch"
      readIORef world `shouldReturn` emptyWorld

    it "reports a brick failure instead of values" $ do
      world <- newIORef emptyWorld
      let layout = layoutOf "failing" $ do
            only <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            lay team (TeamInput "One Man Band") (TeamReferences only only)
      result <- runLayout demoRegistry (demoMasons (worldMasons world)) layout
      case result of
        Left (RunBricksFailed report) ->
          fmap (map laidId . planLaid) (reportPartial report) `shouldBe` Just ["b0"]
        _ -> expectationFailure "expected a brick failure"

  describe "plan JSON" $ do
    it "parses a plan without a format version" $
      fmap planLaid (eitherDecode "{\"name\":\"bare\",\"laid\":[]}") `shouldBe` Right []

    it "ignores a roots key from an older plan" $
      fmap planLaid (eitherDecode "{\"name\":\"bare\",\"roots\":{\"a\":\"b0\"},\"laid\":[]}") `shouldBe` Right []

    it "writes the format version" $
      case toJSON (layoutPlan seedCreated) of
        Object fields -> KeyMap.lookup "formatVersion" fields `shouldBe` Just (toJSON (1 :: Int))
        _ -> expectationFailure "expected a JSON object"

    it "rejects an unknown format version" $
      (eitherDecode "{\"formatVersion\":2,\"name\":\"bare\",\"laid\":[]}" :: Either String Plan)
        `shouldSatisfy` either (const True) (const False)

    it "round-trips a plan" $
      eitherDecode (encode (layoutPlan seedCreated)) `shouldBe` Right (layoutPlan seedCreated)

  describe "runPathsFor" $ do
    it "drops the .wall.json suffix from default artifact names" $
      runPathsFor "hello.wall.json" Nothing Nothing
        `shouldBe` RunPaths "hello.runlog.json" "hello.partial.wall.json"

    it "honours explicit paths" $
      runPathsFor "hello.wall.json" (Just "a.json") (Just "b.json")
        `shouldBe` RunPaths "a.json" "b.json"
