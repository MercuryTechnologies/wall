module Main (main) where

import Data.Aeson (encode)
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Text qualified as T
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr, stdout)
import Text.Read (readMaybe)
import Wall (Backend, ioBackend, wallMain)
import Wall.Graphula

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    ["generate"] -> withCapabilities (`generateWith` 0)
    ["generate", seed] ->
      maybe
        (failWith ("invalid seed: " <> seed))
        (\parsed -> withCapabilities (`generateWith` parsed))
        (readMaybe seed)
    ["rows"] -> do
      path <- databasePath
      withSqliteCapabilitiesAt path migrateAll $ \backend _ ->
        tableRows backend >>= LBS8.hPutStrLn stdout . encode
    _ -> wallMain universityRegistry withBackend

withCapabilities :: (EntityCapabilities IO -> IO a) -> IO a
withCapabilities action = do
  path <- databasePath
  withSqliteCapabilitiesAt path migrateAll $ \_ capabilities -> action capabilities

withBackend :: (Backend University -> IO a) -> IO a
withBackend action = withCapabilities (action . ioBackend . entityMasons)

databasePath :: IO T.Text
databasePath = maybe ":memory:" T.pack <$> lookupEnv "WALL_DB"

generateWith :: EntityCapabilities IO -> Int -> IO ()
generateWith capabilities seed = do
  run <- runGraphulaT (graphulaConfig "fixtures" seed) capabilities simpleGraph
  case graphulaOutcome run of
    Left failure -> failWith (show failure)
    Right _ -> LBS8.hPutStrLn stdout (encode (graphulaPlan run))

failWith :: String -> IO a
failWith message = hPutStrLn stderr message >> exitFailure
