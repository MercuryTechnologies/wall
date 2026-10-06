module Wall.Runner (
  RunError (..),
  RunCause (..),
  RunOutcome (..),
  RunRecord (..),
  RunLog (..),
  RunReport (..),
  runCommitted,
  runLoaded,
  runBlueprint,
  describeRunError,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (except, runExceptT, throwE, withExceptT)
import Data.Aeson (Result (..), ToJSON (..), Value, encode, fromJSON, object, (.=))
import Data.Dynamic (Dynamic, toDyn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE

import Wall.Blueprint (Blueprint (..), Laid (..))
import Wall.Brick (Brick (..), BrickKey (..), UniqueKey (..))
import Wall.Dependencies (BrickId (..), DependencyError (..), HasDependencies (..))
import Wall.Load (Loaded (..), loadBlueprint)
import Wall.Registry (BrickRegistry)
import Wall.Validation (getValidation)

data RunError = RunError
  { runErrorId :: Text
  , runErrorBrick :: BrickKey
  , runErrorCause :: RunCause
  }
  deriving stock (Show, Eq)

data RunCause
  = RunCauseDependency DependencyError
  | RunCauseValidation (NonEmpty Value)
  | RunCauseUniqueConflict UniqueKey BrickId Value Value
  | RunCauseBrick Value
  deriving stock (Show, Eq)

instance ToJSON RunError where
  toJSON RunError {runErrorId, runErrorBrick, runErrorCause} =
    object
      [ "id" .= runErrorId
      , "brick" .= runErrorBrick
      , "cause" .= runErrorCause
      ]

instance ToJSON RunCause where
  toJSON = \case
    RunCauseDependency (MissingSlot slot) ->
      object ["kind" .= ("dependency" :: Text), "problem" .= ("missing slot" :: Text), "slot" .= slot]
    RunCauseDependency (SlotTypeMismatch slot expected actual) ->
      object
        [ "kind" .= ("dependency" :: Text)
        , "problem" .= ("slot type mismatch" :: Text)
        , "slot" .= slot
        , "expected" .= show expected
        , "actual" .= show actual
        ]
    RunCauseValidation errors ->
      object ["kind" .= ("validation" :: Text), "errors" .= errors]
    RunCauseUniqueConflict uniqueKey existingId existingInput conflictingInput ->
      object
        [ "kind" .= ("unique conflict" :: Text)
        , "uniqueKey" .= uniqueKeyText uniqueKey
        , "existingId" .= brickIdText existingId
        , "existingInput" .= existingInput
        , "conflictingInput" .= conflictingInput
        ]
    RunCauseBrick cause ->
      object ["kind" .= ("brick" :: Text), "error" .= cause]

describeRunError :: RunError -> Text
describeRunError RunError {runErrorId, runErrorBrick, runErrorCause} =
  runErrorId <> " (" <> brickKeyText runErrorBrick <> "): " <> describeCause runErrorCause
  where
    describeCause = \case
      RunCauseDependency (MissingSlot slot) -> "missing dependency slot " <> slot
      RunCauseDependency (SlotTypeMismatch slot _ _) -> "dependency slot " <> slot <> " has the wrong type"
      RunCauseValidation errors -> "validation failed: " <> compact (toJSON errors)
      RunCauseUniqueConflict uniqueKey existingId _ _ ->
        "unique key " <> uniqueKeyText uniqueKey <> " already used by " <> brickIdText existingId <> " with different inputs"
      RunCauseBrick cause -> "brick failed: " <> compact cause
    compact = TL.toStrict . TLE.decodeUtf8 . encode

data RunRecord = RunRecord
  { recordId :: Text
  , recordBrick :: BrickKey
  , recordInput :: Value
  , recordOutput :: Value
  }
  deriving stock (Show, Eq)

instance ToJSON RunRecord where
  toJSON RunRecord {recordId, recordBrick, recordInput, recordOutput} =
    object
      [ "id" .= recordId
      , "brick" .= recordBrick
      , "input" .= recordInput
      , "output" .= recordOutput
      ]

data RunOutcome = RunOutcome
  { runRecords :: [RunRecord]
  , runFailure :: Maybe RunError
  }
  deriving stock (Show, Eq)

runCommitted :: RunOutcome -> Map BrickId Value
runCommitted outcome =
  Map.fromList (map (\record -> (BrickId (recordId record), recordOutput record)) (runRecords outcome))

data RunLog = RunLog
  { runLogBlueprint :: Text
  , runLogRecords :: [RunRecord]
  , runLogFailure :: Maybe RunError
  }
  deriving stock (Show, Eq)

instance ToJSON RunLog where
  toJSON RunLog {runLogBlueprint, runLogRecords, runLogFailure} =
    object
      [ "blueprint" .= runLogBlueprint
      , "records" .= runLogRecords
      , "failure" .= runLogFailure
      ]

data RunReport = RunReport
  { reportLog :: RunLog
  , reportPrefix :: Maybe Blueprint
  }
  deriving stock (Show, Eq)

runBlueprint :: BrickRegistry -> Value -> IO (Either (NonEmpty Text) RunReport)
runBlueprint registry value = case loadBlueprint registry value of
  Left errors -> pure (Left errors)
  Right loaded -> do
    outcome <- runLoaded loaded
    pure (Right (RunReport (logOf outcome) (prefixOf outcome)))
  where
    name = case fromJSON value of
      Success blueprint -> blueprintName blueprint
      Error _ -> ""
    logOf outcome =
      RunLog
        { runLogBlueprint = name
        , runLogRecords = runRecords outcome
        , runLogFailure = runFailure outcome
        }
    prefixOf outcome = case (runFailure outcome, fromJSON value) of
      (Just _, Success blueprint) ->
        let committed = Set.fromList (map recordId (runRecords outcome))
         in Just blueprint {blueprintLaid = filter (\laid -> Set.member (laidId laid) committed) (blueprintLaid blueprint)}
      _ -> Nothing

data RunnerOutput = RunnerOutput
  { runnerOutputValue :: Value
  , runnerOutputDynamic :: Dynamic
  }

data RunnerState = RunnerState
  { runnerOutputs :: Map BrickId RunnerOutput
  , runnerUniques :: Map (BrickKey, UniqueKey) (BrickId, Value, RunnerOutput)
  , runnerRecords :: [RunRecord]
  }

runLoaded :: [Loaded] -> IO RunOutcome
runLoaded = go (RunnerState Map.empty Map.empty [])
  where
    go state [] = pure (RunOutcome (reverse (runnerRecords state)) Nothing)
    go state (loaded : rest) =
      runBrick state loaded >>= \case
        Left failure ->
          pure (RunOutcome (reverse (runnerRecords state)) (Just failure))
        Right state' -> go state' rest

runBrick :: RunnerState -> Loaded -> IO (Either RunError RunnerState)
runBrick state Loaded {loadedId, loadedBrick, loadedInput, loadedDependencies, loadedCreateIO} =
  runExceptT $ case existingUnique of
    Just (uniqueKey, existingId, storedInputs, output)
      | storedInputs == toJSON loadedInput ->
          pure (record output state)
      | otherwise ->
          throwE
            ( runError
                (RunCauseUniqueConflict uniqueKey existingId storedInputs (toJSON loadedInput))
            )
    Nothing -> do
      dynamics <- orFail RunCauseDependency (Map.traverseWithKey resolveSlot loadedDependencies)
      wired <- orFail RunCauseDependency (buildDependencies dynamics)
      orFail
        (RunCauseValidation . fmap toJSON)
        (getValidation (brickValidation loadedBrick loadedInput wired))
      built <- liftIO (loadedCreateIO loadedInput wired)
      output <- orFail (RunCauseBrick . toJSON) built
      pure (commitFresh (RunnerOutput (toJSON output) (toDyn output)))
  where
    runError = RunError loadedId (brickKey loadedBrick)

    orFail cause = withExceptT (runError . cause) . except

    existingUnique = do
      uniqueKey <- brickUniqueBy loadedBrick loadedInput
      (existingId, storedInputs, output) <-
        Map.lookup (brickKey loadedBrick, uniqueKey) (runnerUniques state)
      pure (uniqueKey, existingId, storedInputs, output)

    resolveSlot slot target = case Map.lookup target (runnerOutputs state) of
      Nothing -> Left (MissingSlot slot)
      Just found -> Right (runnerOutputDynamic found)

    record output current =
      current
        { runnerOutputs = Map.insert (BrickId loadedId) output (runnerOutputs current)
        , runnerRecords =
            RunRecord
              { recordId = loadedId
              , recordBrick = brickKey loadedBrick
              , recordInput = toJSON loadedInput
              , recordOutput = runnerOutputValue output
              }
              : runnerRecords current
        }

    commitFresh output =
      record
        output
        state
          { runnerUniques = case brickUniqueBy loadedBrick loadedInput of
              Nothing -> runnerUniques state
              Just uniqueKey ->
                Map.insert
                  (brickKey loadedBrick, uniqueKey)
                  (BrickId loadedId, toJSON loadedInput, output)
                  (runnerUniques state)
          }
