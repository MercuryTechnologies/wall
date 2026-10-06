module Wall.Cli (
  wallMain,
) where

import Data.Aeson (Result (..), Value, eitherDecode, encode, fromJSON)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (for_)
import Data.Text.IO qualified as TIO
import Options.Applicative hiding (Failure, Success)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Wall.Blueprint (Blueprint)
import Wall.Load (loadBlueprint)
import Wall.Registry (BrickRegistry, catalogOf)
import Wall.Template (spliceFill, templateOf)

data Command
  = CommandCatalog
  | CommandGraph FilePath
  | CommandTemplate FilePath
  | CommandSplice FilePath FilePath
  | CommandLint FilePath

wallMain :: BrickRegistry -> IO ()
wallMain registry = execParser commandInfo >>= run
  where
    commandInfo =
      info
        (commandParser <**> helper)
        (fullDesc <> progDesc "another brick in the wall")
    run = \case
      CommandCatalog -> BLC.putStrLn (encode (catalogOf registry))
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
    )

blueprintArgument :: Parser FilePath
blueprintArgument =
  strArgument (metavar "BLUEPRINT" <> help "blueprint file (JSON)")

fillArgument :: Parser FilePath
fillArgument =
  strArgument (metavar "FILL" <> help "fill file (JSON object keyed by brick id)")
