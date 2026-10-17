module Wall.RunLogSpec (spec) where

import Control.Monad (when)
import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Data.Text (Text)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  let layout = graphOf "the-wall" seedPost
      echoed = graphOf "the-wall" $ do
        seeded <- seedTeam
        _ <- welcome seeded
        lay
          post
          (PostInput "Another Brick in the Wall, Part II" "Teacher, leave them kids alone")
          (seededAdmin seeded, seededTeam seeded)
      execute candidate = do
        world <- newIORef emptyWorld
        report <- runLayout exampleBricks (fixtureCapabilities world) (toJSON candidate)
        pure (world, report)
  describe "runLayout" $ do
    it "outside the wall: a successful run logs every brick with its provenance" $ do
      (_, report) <- execute layout
      case report of
        Left errors -> expectationFailure (show errors)
        Right RunReport {reportLog, reportPrefix} -> do
          runLogLayout reportLog `shouldBe` "the-wall"
          runLogFailure reportLog `shouldBe` Nothing
          reportPrefix `shouldBe` Nothing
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

    it "stop: a failure logs the error and dumps only the committed prefix" $ do
      (world, report) <- execute echoed
      case report of
        Left errors -> expectationFailure (show errors)
        Right RunReport {reportLog, reportPrefix} -> do
          runLogFailure reportLog
            `shouldBe` Just
              ( RunError
                  "b4"
                  (BrickKey "post")
                  (RunCauseBrick (toJSON DuplicatePost))
              )
          map recordId (runLogRecords reportLog) `shouldBe` ["b0", "b1", "b2", "b3"]
          fmap (map laidId . layoutLaid) reportPrefix `shouldBe` Just ["b0", "b1", "b2", "b3"]
          fmap layoutName reportPrefix `shouldBe` Just "the-wall"
      finalWorld <- readIORef world
      length (worldPosts finalWorld) `shouldBe` 1

    it "the wall: a layout that fails to load reports lint errors and runs nothing" $ do
      let unknown = layout {layoutLaid = map (\laid -> laid {laidBrick = BrickKey "nobody"}) (layoutLaid layout)}
      (world, report) <- execute unknown
      report `shouldSatisfy` either (const True) (const False)
      readIORef world `shouldReturn` emptyWorld

  describe "runCommand" $ do
    let withFiles action = do
          directory <- getTemporaryDirectory
          let layoutFile = directory </> "wall-run-log-spec.wall.json"
              paths =
                RunPaths
                  { runPathsLog = layoutFile <> ".runlog.json"
                  , runPathsPrefix = layoutFile <> ".prefix.wall.json"
                  }
              cleanup = mapM_ removeIfPresent [layoutFile, runPathsLog paths, runPathsPrefix paths]
              removeIfPresent file = doesFileExist file >>= \present -> when present (removeFile file)
          cleanup
          result <- action layoutFile paths
          cleanup
          pure result

    it "wall run: success writes a four-brick run log and no prefix" $
      withFiles $ \layoutFile paths -> do
        BL.writeFile layoutFile (encode layout)
        world <- newIORef emptyWorld
        succeeded <- runCommand exampleBricks (fixtureCapabilities world) layoutFile paths
        succeeded `shouldBe` True
        logged <- decode <$> BL.readFile (runPathsLog paths) :: IO (Maybe Value)
        fmap (length . recordsOf) logged `shouldBe` Just 4
        doesFileExist (runPathsPrefix paths) `shouldReturn` False

    it "wall run: failure writes the run log and a prefix with only earlier bricks" $
      withFiles $ \layoutFile paths -> do
        BL.writeFile layoutFile (encode echoed)
        world <- newIORef emptyWorld
        succeeded <- runCommand exampleBricks (fixtureCapabilities world) layoutFile paths
        succeeded `shouldBe` False
        logged <- decode <$> BL.readFile (runPathsLog paths) :: IO (Maybe Value)
        fmap (length . recordsOf) logged `shouldBe` Just 4
        prefix <- decode <$> BL.readFile (runPathsPrefix paths) :: IO (Maybe Layout)
        fmap (map laidId . layoutLaid) prefix `shouldBe` Just ["b0", "b1", "b2", "b3"]
  where
    recordsOf = \case
      Object fields | Just (Array records) <- KeyMap.lookup "records" fields -> toList records
      _ -> []
