module Wall.RunLogSpec (spec) where

import Control.Monad (when)
import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Data.Text (Text)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  let plan = planOf "the-wall" (noOutput <$ seedPost)
      echoed = planOf "the-wall" $ do
        seeded <- seedTeam
        _ <- welcome seeded
        noOutput
          <$ lay
            post
            (PostInput "Another Brick in the Wall, Part II" "Teacher, leave them kids alone")
            (PostReferences (seededAdmin seeded) (seededTeam seeded))
      execute candidate = do
        world <- newIORef emptyWorld
        report <- runPlan demoRegistry (demoMasons (worldMasons world)) candidate
        pure (world, report)
  describe "runPlan" $ do
    it "outside the wall: a successful run logs every brick with its provenance" $ do
      (_, report) <- execute plan
      case report of
        Left failure -> expectationFailure (show failure)
        Right (RunReport {reportLog, reportPartial}) -> do
          runLogPlan reportLog `shouldBe` "the-wall"
          runLogFailure reportLog `shouldBe` Nothing
          reportPartial `shouldBe` Nothing
          map recordId (runLogRecords reportLog) `shouldBe` ["b0", "b1", "b2", "b3"]
          map recordBrick (runLogRecords reportLog)
            `shouldBe` [BrickKey "user", BrickKey "user", BrickKey "team", BrickKey "post"]
          map recordOutput (runLogRecords reportLog)
            `shouldBe` [ toJSON (UserOutput (UserId "u0"))
                       , toJSON (UserOutput (UserId "u1"))
                       , toJSON (TeamOutput (TeamId "t0"))
                       , toJSON (PostOutput (PostId "p0"))
                       ]
          recordInput (runLogRecords reportLog !! 3)
            `shouldBe` object ["title" .= ("Another Brick in the Wall, Part II" :: Text), "body" .= ("We don't need no education" :: Text)]

    it "stop: a failure logs the error and dumps only the committed bricks" $ do
      (world, report) <- execute echoed
      case report of
        Right _ -> expectationFailure "expected a brick failure"
        Left (RunLoadFailed errors) -> expectationFailure (show errors)
        Left (RunOutputsMismatch problems) -> expectationFailure (show problems)
        Left (RunBricksFailed RunReport {reportLog, reportPartial}) -> do
          runLogFailure reportLog
            `shouldBe` Just
              ( RunError
                  "b4"
                  (BrickKey "post")
                  (RunCauseBrick (postFailure DuplicatePost))
              )
          map recordId (runLogRecords reportLog) `shouldBe` ["b0", "b1", "b2", "b3"]
          fmap (map laidId . planLaid) reportPartial `shouldBe` Just ["b0", "b1", "b2", "b3"]
          fmap planName reportPartial `shouldBe` Just "the-wall"
      finalWorld <- readIORef world
      length (worldPosts finalWorld) `shouldBe` 1

    it "the wall: a plan that fails to load reports lint errors and runs nothing" $ do
      let unknown = plan {planLaid = map (\laid -> laid {laidBrick = BrickKey "nobody"}) (planLaid plan)}
      (world, report) <- execute unknown
      report `shouldSatisfy` \case
        Left (RunLoadFailed _) -> True
        _ -> False
      readIORef world `shouldReturn` emptyWorld

  describe "runCommand" $ do
    let withFiles action = do
          directory <- getTemporaryDirectory
          let layoutFile = directory </> "wall-run-log-spec.wall.json"
              paths =
                RunPaths
                  { runPathsLog = directory </> "wall-run-log-spec.runlog.json"
                  , runPathsPartial = directory </> "wall-run-log-spec.partial.wall.json"
                  }
              cleanup = mapM_ removeIfPresent [layoutFile, runPathsLog paths, runPathsPartial paths]
              removeIfPresent file = doesFileExist file >>= \present -> when present (removeFile file)
          cleanup
          result <- action layoutFile paths
          cleanup
          pure result

    it "wall run: success writes a four-brick run log and no partial plan" $
      withFiles $ \layoutFile paths -> do
        LBS.writeFile layoutFile (encode plan)
        world <- newIORef emptyWorld
        succeeded <- runCommand demoRegistry (worldBackend world) layoutFile paths
        succeeded `shouldBe` True
        logged <- decode <$> LBS.readFile (runPathsLog paths) :: IO (Maybe Value)
        fmap (length . recordsOf) logged `shouldBe` Just 4
        doesFileExist (runPathsPartial paths) `shouldReturn` False

    it "wall run: failure writes the run log and a partial plan with only earlier bricks" $
      withFiles $ \layoutFile paths -> do
        LBS.writeFile layoutFile (encode echoed)
        world <- newIORef emptyWorld
        succeeded <- runCommand demoRegistry (worldBackend world) layoutFile paths
        succeeded `shouldBe` False
        logged <- decode <$> LBS.readFile (runPathsLog paths) :: IO (Maybe Value)
        fmap (length . recordsOf) logged `shouldBe` Just 4
        partial <- decode <$> LBS.readFile (runPathsPartial paths) :: IO (Maybe Plan)
        fmap (map laidId . planLaid) partial `shouldBe` Just ["b0", "b1", "b2", "b3"]
  where
    recordsOf = \case
      Object fields | Just (Array records) <- KeyMap.lookup "records" fields -> toList records
      _ -> []
