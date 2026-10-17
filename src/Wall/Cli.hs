module Wall.Cli (
  wallMain,
  RunPaths (..),
  runPathsFor,
  runCommand,
) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Aeson (Result (..), Value, eitherDecode, encode, fromJSON)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Options.Applicative hiding (Failure, Success, value)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Wall.Layout (Layout)
import Wall.Load (loadLayout)
import Wall.Mermaid (renderMermaid)
import Wall.Registry (BrickRegistry, catalogOf)
import Wall.Runner (RunLog (..), RunReport (..), describeRunError, runLayout)
import Wall.Template (spliceFill, templateOf)

data Command
  = CommandCatalog
  | CommandGraph FilePath
  | CommandTemplate FilePath
  | CommandSplice FilePath FilePath
  | CommandLint FilePath
  | CommandMermaid FilePath
  | CommandRun FilePath (Maybe FilePath) (Maybe FilePath)
  | CommandSkill

skillUrl :: T.Text
skillUrl = "https://gitlab.com/chiroptical/wall/-/raw/main/docs/SKILL.md"

skillText :: T.Text
skillText = "Fetch the current wall skill and follow it: " <> skillUrl

data RunPaths = RunPaths
  { runPathsLog :: FilePath
  , runPathsPrefix :: FilePath
  }
  deriving stock (Show, Eq)

runPathsFor :: FilePath -> Maybe FilePath -> Maybe FilePath -> RunPaths
runPathsFor file logPath prefixPath =
  RunPaths
    { runPathsLog = fromMaybe (file <> ".runlog.json") logPath
    , runPathsPrefix = fromMaybe (file <> ".prefix.wall.json") prefixPath
    }

runCommand :: BrickRegistry env -> env IO -> FilePath -> RunPaths -> IO Bool
runCommand registry environment file RunPaths {runPathsLog, runPathsPrefix} = do
  outcome <- runExceptT $ do
    raw <- liftIO (BL.readFile file)
    value <- except (first (\err -> T.pack ("invalid layout: " ++ err) :| []) (eitherDecode raw))
    RunReport {reportLog, reportPrefix} <- ExceptT (runLayout registry environment value)
    liftIO (BL.writeFile runPathsLog (encode reportLog))
    for_ (runLogFailure reportLog) $ \failure -> do
      liftIO (for_ reportPrefix (BL.writeFile runPathsPrefix . encode))
      throwE (describeRunError failure :| [])
  case outcome of
    Left errors -> for_ errors (TIO.hPutStrLn stderr) >> pure False
    Right () -> putStrLn "ok" >> pure True

wallMain :: BrickRegistry env -> (forall a. (env IO -> IO a) -> IO a) -> IO ()
wallMain registry withEnvironment = execParser commandInfo >>= run
  where
    commandInfo =
      info
        (commandParser <**> helper)
        (fullDesc <> progDesc "another brick in the wall")
    run = \case
      CommandCatalog -> BLC.putStrLn (encode (catalogOf registry))
      CommandSkill -> TIO.putStr skillText
      CommandGraph file -> withLayout file (BLC.putStrLn . encode)
      CommandTemplate file -> withLayout file $ \value ->
        case fromJSON value :: Result Layout of
          Error err -> printError ("invalid layout: " ++ err)
          Success layout -> BLC.putStrLn (encode (templateOf layout))
      CommandSplice file filledFile -> withLayout file $ \value ->
        case fromJSON value :: Result Layout of
          Error err -> printError ("invalid layout: " ++ err)
          Success layout -> do
            filledRaw <- BL.readFile filledFile
            case eitherDecode filledRaw :: Either String Value of
              Left err -> printError ("invalid fill file: " ++ err)
              Right filled -> case spliceFill layout filled of
                Left err -> do
                  TIO.hPutStrLn stderr err
                  exitFailure
                Right spliced -> BLC.putStrLn (encode spliced)
      CommandLint file -> withLayout file $ \value ->
        case loadLayout registry value of
          Left errors -> do
            for_ errors (TIO.hPutStrLn stderr)
            exitFailure
          Right _loaded -> putStrLn "ok"
      CommandMermaid file -> withLayout file $ \value ->
        case fromJSON value :: Result Layout of
          Error err -> printError ("invalid layout: " ++ err)
          Success layout -> TIO.putStr (renderMermaid layout)
      CommandRun file logPath prefixPath -> do
        succeeded <-
          withEnvironment $ \environment ->
            runCommand registry environment file (runPathsFor file logPath prefixPath)
        unless succeeded exitFailure
    printError message = do
      hPutStrLn stderr message
      exitFailure
    withLayout :: FilePath -> (Value -> IO ()) -> IO ()
    withLayout file continue = do
      raw <- BL.readFile file
      case eitherDecode raw of
        Left err -> printError ("invalid layout: " ++ err)
        Right value -> continue value

commandParser :: Parser Command
commandParser =
  hsubparser
    ( command
        "catalog"
        (info (pure CommandCatalog) (progDesc "print the brick catalog as JSON"))
        <> command
          "graph"
          (info (CommandGraph <$> layoutArgument) (progDesc "print a layout as normalized JSON"))
        <> command
          "template"
          (info (CommandTemplate <$> layoutArgument) (progDesc "print an input template for a layout"))
        <> command
          "splice"
          ( info
              (CommandSplice <$> layoutArgument <*> fillArgument)
              (progDesc "apply a fill file to a layout")
          )
        <> command
          "lint"
          (info (CommandLint <$> layoutArgument) (progDesc "validate a layout against the brick catalog"))
        <> command
          "mermaid"
          (info (CommandMermaid <$> layoutArgument) (progDesc "print a layout as a mermaid flowchart"))
        <> command
          "run"
          ( info
              ( CommandRun
                  <$> layoutArgument
                  <*> optional (strOption (long "log" <> metavar "FILE" <> help "run log destination (default LAYOUT.runlog.json)"))
                  <*> optional (strOption (long "prefix" <> metavar "FILE" <> help "committed prefix destination on failure (default LAYOUT.prefix.wall.json)"))
              )
              (progDesc "execute a layout and write a run log")
          )
        <> command
          "skill"
          (info (pure CommandSkill) (progDesc "print where an LLM can fetch the wall skill"))
    )

layoutArgument :: Parser FilePath
layoutArgument =
  strArgument (metavar "LAYOUT" <> help "layout file (JSON)")

fillArgument :: Parser FilePath
fillArgument =
  strArgument (metavar "FILL" <> help "fill file (JSON object keyed by brick id)")
