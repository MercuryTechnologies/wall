module Wall.Cli (
  wallMain,
  RunPaths (..),
  runPathsFor,
  runCommand,
) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Aeson (Value, eitherDecode, encode)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (for_)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Options.Applicative hiding (Failure, Success, value)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Wall.Layout (describeOutputsProblem, noOutput)
import Wall.Load (loadPlan)
import Wall.Mermaid (renderMermaid)
import Wall.Plan (Plan)
import Wall.Registry (BrickRegistry, catalogOf)
import Wall.Runner (RunFailure (..), RunLog (..), RunReport (..), describeRunError, runPlan)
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
  , runPathsPartial :: FilePath
  }
  deriving stock (Show, Eq)

runPathsFor :: FilePath -> Maybe FilePath -> Maybe FilePath -> RunPaths
runPathsFor file logPath partialPath =
  RunPaths
    { runPathsLog = fromMaybe (stem <> ".runlog.json") logPath
    , runPathsPartial = fromMaybe (stem <> ".partial.wall.json") partialPath
    }
  where
    stem
      | ".wall.json" `isSuffixOf` file = dropSuffix ".wall.json"
      | ".json" `isSuffixOf` file = dropSuffix ".json"
      | otherwise = file
    dropSuffix suffix = take (length file - length (suffix :: String)) file

runCommand :: BrickRegistry env -> env IO -> FilePath -> RunPaths -> IO Bool
runCommand registry environment file RunPaths {runPathsLog, runPathsPartial} = do
  outcome <- runExceptT $ do
    raw <- liftIO (BL.readFile file)
    plan <- except (first (\err -> T.pack ("invalid plan: " ++ err) :| []) (eitherDecode raw))
    result <- liftIO (runPlan registry environment plan noOutput)
    case result of
      Left (RunLoadFailed errors) -> throwE errors
      Left (RunOutputsMismatch problems) -> throwE (fmap describeOutputsProblem problems)
      Left (RunBricksFailed RunReport {reportLog, reportPartial}) -> do
        liftIO (BL.writeFile runPathsLog (encode reportLog))
        liftIO (for_ reportPartial (BL.writeFile runPathsPartial . encode))
        throwE (maybe ("run failed" :| []) ((:| []) . describeRunError) (runLogFailure reportLog))
      Right ((), RunReport {reportLog}) -> liftIO (BL.writeFile runPathsLog (encode reportLog))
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
      CommandGraph file -> withPlan file (BLC.putStrLn . encode)
      CommandTemplate file -> withPlan file (BLC.putStrLn . encode . templateOf)
      CommandSplice file filledFile -> withPlan file $ \plan -> do
        filledRaw <- BL.readFile filledFile
        case eitherDecode filledRaw :: Either String Value of
          Left err -> printError ("invalid fill file: " ++ err)
          Right filled -> case spliceFill plan filled of
            Left err -> do
              TIO.hPutStrLn stderr err
              exitFailure
            Right spliced -> BLC.putStrLn (encode spliced)
      CommandLint file -> withPlan file $ \plan ->
        case loadPlan registry plan of
          Left errors -> do
            for_ errors (TIO.hPutStrLn stderr)
            exitFailure
          Right _loaded -> putStrLn "ok"
      CommandMermaid file -> withPlan file (TIO.putStr . renderMermaid)
      CommandRun file logPath partialPath -> do
        succeeded <-
          withEnvironment $ \environment ->
            runCommand registry environment file (runPathsFor file logPath partialPath)
        unless succeeded exitFailure
    printError message = do
      hPutStrLn stderr message
      exitFailure
    withPlan :: FilePath -> (Plan -> IO ()) -> IO ()
    withPlan file continue = do
      raw <- BL.readFile file
      case eitherDecode raw of
        Left err -> printError ("invalid plan: " ++ err)
        Right plan -> continue plan

commandParser :: Parser Command
commandParser =
  hsubparser
    ( command
        "catalog"
        (info (pure CommandCatalog) (progDesc "print the brick catalog as JSON"))
        <> command
          "graph"
          (info (CommandGraph <$> planArgument) (progDesc "print a plan as normalized JSON"))
        <> command
          "template"
          (info (CommandTemplate <$> planArgument) (progDesc "print an input template for a plan"))
        <> command
          "splice"
          ( info
              (CommandSplice <$> planArgument <*> fillArgument)
              (progDesc "apply a fill file to a plan")
          )
        <> command
          "lint"
          (info (CommandLint <$> planArgument) (progDesc "validate a plan against the brick catalog"))
        <> command
          "mermaid"
          (info (CommandMermaid <$> planArgument) (progDesc "print a plan as a mermaid flowchart"))
        <> command
          "run"
          ( info
              ( CommandRun
                  <$> planArgument
                  <*> optional (strOption (long "log" <> metavar "FILE" <> help "run log destination (default PLAN.runlog.json)"))
                  <*> optional (strOption (long "partial" <> metavar "FILE" <> help "partial plan destination on failure (default PLAN.partial.wall.json)"))
              )
              (progDesc "execute a plan and write a run log")
          )
        <> command
          "skill"
          (info (pure CommandSkill) (progDesc "print where an LLM can fetch the wall skill"))
    )

planArgument :: Parser FilePath
planArgument =
  strArgument (metavar "PLAN" <> help "plan file (JSON)")

fillArgument :: Parser FilePath
fillArgument =
  strArgument (metavar "FILL" <> help "fill file (JSON object keyed by brick id)")
