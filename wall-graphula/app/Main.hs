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
  path <- maybe ":memory:" T.pack <$> lookupEnv "WALL_DB"
  withSqliteCapabilitiesAt path migrateAll $ \backend capabilities -> case arguments of
    ["generate"] -> generateWith capabilities 0
    ["generate", seed] -> maybe (failWith ("invalid seed: " <> seed)) (generateWith capabilities) (readMaybe seed)
    ["rows"] -> tableRows backend >>= BLC.putStrLn . encode
    _ -> wallMain (entityBricks capabilities)

generateWith :: EntityCapabilities IO -> Int -> IO ()
generateWith capabilities seed = do
  run <- runGraphulaT (graphulaConfig "fixtures" seed) capabilities simpleGraph
  case graphulaOutcome run of
    Left failure -> failWith (show failure)
    Right _ -> BLC.putStrLn (encode (graphulaBlueprint run))

failWith :: String -> IO a
failWith message = hPutStrLn stderr message >> exitFailure
