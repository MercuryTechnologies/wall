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
  let blueprint = graphOf "the-wall" seedPost
      faulty =
        blueprint
          { blueprintLaid =
              map
                ( \laid ->
                    if laidId laid == "b3"
                      then
                        laid
                          { laidInputs =
                              object ["title" .= ("" :: Text), "body" .= ("Teacher, leave them kids alone" :: Text)]
                          }
                      else laid
                )
                (blueprintLaid blueprint)
          }
      execute candidate = do
        world <- newIORef emptyWorld
        report <- runBlueprint (exampleBricks world) (toJSON candidate)
        pure (world, report)
  describe "runBlueprint" $ do
    it "outside the wall: a successful run logs every brick with its provenance" $ do
      (_, report) <- execute blueprint
      case report of
        Left errors -> expectationFailure (show errors)
        Right RunReport {reportLog, reportPrefix} -> do
          runLogBlueprint reportLog `shouldBe` "the-wall"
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
      (world, report) <- execute faulty
      case report of
        Left errors -> expectationFailure (show errors)
        Right RunReport {reportLog, reportPrefix} -> do
          runLogFailure reportLog
            `shouldBe` Just (RunError "b3" (BrickKey "post") (RunCauseBrick (toJSON TitleEmpty)))
          map recordId (runLogRecords reportLog) `shouldBe` ["b0", "b1", "b2"]
          fmap (map laidId . blueprintLaid) reportPrefix `shouldBe` Just ["b0", "b1", "b2"]
          fmap blueprintName reportPrefix `shouldBe` Just "the-wall"
      finalWorld <- readIORef world
      worldPosts finalWorld `shouldBe` []

    it "the wall: a blueprint that fails to load reports lint errors and runs nothing" $ do
      let unknown = blueprint {blueprintLaid = map (\laid -> laid {laidBrick = BrickKey "nobody"}) (blueprintLaid blueprint)}
      (world, report) <- execute unknown
      report `shouldSatisfy` either (const True) (const False)
      readIORef world `shouldReturn` emptyWorld

  describe "runCommand" $ do
    let withFiles action = do
          directory <- getTemporaryDirectory
          let blueprintFile = directory </> "wall-run-log-spec.wall.json"
              paths =
                RunPaths
                  { runPathsLog = blueprintFile <> ".runlog.json"
                  , runPathsPrefix = blueprintFile <> ".prefix.wall.json"
                  }
              cleanup = mapM_ removeIfPresent [blueprintFile, runPathsLog paths, runPathsPrefix paths]
              removeIfPresent file = doesFileExist file >>= \present -> when present (removeFile file)
          cleanup
          result <- action blueprintFile paths
          cleanup
          pure result

    it "wall run: success writes a four-brick run log and no prefix" $
      withFiles $ \blueprintFile paths -> do
        BL.writeFile blueprintFile (encode blueprint)
        world <- newIORef emptyWorld
        succeeded <- runCommand (exampleBricks world) blueprintFile paths
        succeeded `shouldBe` True
        logged <- decode <$> BL.readFile (runPathsLog paths) :: IO (Maybe Value)
        fmap (length . recordsOf) logged `shouldBe` Just 4
        doesFileExist (runPathsPrefix paths) `shouldReturn` False

    it "wall run: failure writes the run log and a prefix with only earlier bricks" $
      withFiles $ \blueprintFile paths -> do
        BL.writeFile blueprintFile (encode faulty)
        world <- newIORef emptyWorld
        succeeded <- runCommand (exampleBricks world) blueprintFile paths
        succeeded `shouldBe` False
        logged <- decode <$> BL.readFile (runPathsLog paths) :: IO (Maybe Value)
        fmap (length . recordsOf) logged `shouldBe` Just 3
        prefix <- decode <$> BL.readFile (runPathsPrefix paths) :: IO (Maybe Blueprint)
        fmap (map laidId . blueprintLaid) prefix `shouldBe` Just ["b0", "b1", "b2"]
  where
    recordsOf = \case
      Object fields | Just (Array records) <- KeyMap.lookup "records" fields -> toList records
      _ -> []
