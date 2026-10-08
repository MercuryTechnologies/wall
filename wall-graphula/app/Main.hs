module Main (main) where

import Data.Aeson (encode)
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Text qualified as T
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Wall (wallMain)
import Wall.Graphula

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    ("run" : _) -> withCapabilities (wallMain . entityBricks)
    ["generate"] -> withCapabilities (`generateWith` 0)
    ["generate", seed] ->
      maybe
        (failWith ("invalid seed: " <> seed))
        (\parsed -> withCapabilities (`generateWith` parsed))
        (readMaybe seed)
    ["rows"] -> do
      path <- databasePath
      withSqliteCapabilitiesAt path migrateAll $ \backend _ ->
        tableRows backend >>= BLC.putStrLn . encode
    _ -> wallMain (entityBricks unavailableCapabilities)

withCapabilities :: (EntityCapabilities IO -> IO ()) -> IO ()
withCapabilities action = do
  path <- databasePath
  withSqliteCapabilitiesAt path migrateAll $ \_ capabilities -> action capabilities

databasePath :: IO T.Text
databasePath = maybe ":memory:" T.pack <$> lookupEnv "WALL_DB"

unavailableCapabilities :: EntityCapabilities IO
unavailableCapabilities =
  EntityCapabilities
    { insertEntity = \_ -> failWith "insertEntity unavailable without a database connection"
    , insertKeyedEntity = \_ _ -> failWith "insertKeyedEntity unavailable without a database connection"
    }

generateWith :: EntityCapabilities IO -> Int -> IO ()
generateWith capabilities seed = do
  run <- runGraphulaT (graphulaConfig "fixtures" seed) capabilities simpleGraph
  case graphulaOutcome run of
    Left failure -> failWith (show failure)
    Right _ -> BLC.putStrLn (encode (graphulaLayout run))

failWith :: String -> IO a
failWith message = hPutStrLn stderr message >> exitFailure
