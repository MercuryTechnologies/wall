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

import Wall.Blueprint (Blueprint)
import Wall.Load (loadBlueprint)
import Wall.Mermaid (renderMermaid)
import Wall.Registry (BrickRegistry, catalogOf)
import Wall.Runner (RunLog (..), RunReport (..), describeRunError, runBlueprint)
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

runCommand :: BrickRegistry -> FilePath -> RunPaths -> IO Bool
runCommand registry file RunPaths {runPathsLog, runPathsPrefix} = do
  outcome <- runExceptT $ do
    raw <- liftIO (BL.readFile file)
    value <- except (first (\err -> T.pack ("invalid blueprint: " ++ err) :| []) (eitherDecode raw))
    RunReport {reportLog, reportPrefix} <- ExceptT (runBlueprint registry value)
    liftIO (BL.writeFile runPathsLog (encode reportLog))
    for_ (runLogFailure reportLog) $ \failure -> do
      liftIO (for_ reportPrefix (BL.writeFile runPathsPrefix . encode))
      throwE (describeRunError failure :| [])
  case outcome of
    Left errors -> for_ errors (TIO.hPutStrLn stderr) >> pure False
    Right () -> putStrLn "ok" >> pure True

wallMain :: BrickRegistry -> IO ()
wallMain registry = execParser commandInfo >>= run
  where
    commandInfo =
      info
        (commandParser <**> helper)
        (fullDesc <> progDesc "another brick in the wall")
    run = \case
      CommandCatalog -> BLC.putStrLn (encode (catalogOf registry))
      CommandSkill -> TIO.putStr skillText
      CommandGraph file -> withBlueprint file (BLC.putStrLn . encode)
      CommandTemplate file -> withBlueprint file $ \value ->
        case fromJSON value :: Result Blueprint of
          Error err -> printError ("invalid blueprint: " ++ err)
          Success blueprint -> BLC.putStrLn (encode (templateOf blueprint))
      CommandSplice file filledFile -> withBlueprint file $ \value ->
        case fromJSON value :: Result Blueprint of
          Error err -> printError ("invalid blueprint: " ++ err)
          Success blueprint -> do
            filledRaw <- BL.readFile filledFile
            case eitherDecode filledRaw :: Either String Value of
              Left err -> printError ("invalid fill file: " ++ err)
              Right filled -> case spliceFill blueprint filled of
                Left err -> do
                  TIO.hPutStrLn stderr err
                  exitFailure
                Right spliced -> BLC.putStrLn (encode spliced)
      CommandLint file -> withBlueprint file $ \value ->
        case loadBlueprint registry value of
          Left errors -> do
            for_ errors (TIO.hPutStrLn stderr)
            exitFailure
          Right _loaded -> putStrLn "ok"
      CommandMermaid file -> withBlueprint file $ \value ->
        case fromJSON value :: Result Blueprint of
          Error err -> printError ("invalid blueprint: " ++ err)
          Success blueprint -> TIO.putStr (renderMermaid blueprint)
      CommandRun file logPath prefixPath -> do
        succeeded <- runCommand registry file (runPathsFor file logPath prefixPath)
        unless succeeded exitFailure
    printError message = do
      hPutStrLn stderr message
      exitFailure
    withBlueprint :: FilePath -> (Value -> IO ()) -> IO ()
    withBlueprint file continue = do
      raw <- BL.readFile file
      case eitherDecode raw of
        Left err -> printError ("invalid blueprint: " ++ err)
        Right value -> continue value

commandParser :: Parser Command
commandParser =
  hsubparser
    ( command
        "catalog"
        (info (pure CommandCatalog) (progDesc "print the brick catalog as JSON"))
        <> command
          "graph"
          (info (CommandGraph <$> blueprintArgument) (progDesc "print a blueprint as normalized JSON"))
        <> command
          "template"
          (info (CommandTemplate <$> blueprintArgument) (progDesc "print an input template for a blueprint"))
        <> command
          "splice"
          ( info
              (CommandSplice <$> blueprintArgument <*> fillArgument)
              (progDesc "apply a fill file to a blueprint")
          )
        <> command
          "lint"
          (info (CommandLint <$> blueprintArgument) (progDesc "validate a blueprint against the brick catalog"))
        <> command
          "mermaid"
          (info (CommandMermaid <$> blueprintArgument) (progDesc "print a blueprint as a mermaid flowchart"))
        <> command
          "run"
          ( info
              ( CommandRun
                  <$> blueprintArgument
                  <*> optional (strOption (long "log" <> metavar "FILE" <> help "run log destination (default BLUEPRINT.runlog.json)"))
                  <*> optional (strOption (long "prefix" <> metavar "FILE" <> help "committed prefix destination on failure (default BLUEPRINT.prefix.wall.json)"))
              )
              (progDesc "execute a blueprint and write a run log")
          )
        <> command
          "skill"
          (info (pure CommandSkill) (progDesc "print where an LLM can fetch the wall skill"))
    )

blueprintArgument :: Parser FilePath
blueprintArgument =
  strArgument (metavar "BLUEPRINT" <> help "blueprint file (JSON)")

fillArgument :: Parser FilePath
fillArgument =
  strArgument (metavar "FILL" <> help "fill file (JSON object keyed by brick id)")
