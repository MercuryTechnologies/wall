module Wall.Runner (
  RunError (..),
  RunCause (..),
  RunOutcome (..),
  RunRecord (..),
  RunLog (..),
  RunReport (..),
  runCommitted,
  runLoaded,
  runLayout,
  describeRunError,
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, except, runExceptT, throwE, withExceptT)
import Data.Aeson (Result (..), ToJSON (..), Value (..), encode, fromJSON, object, (.=))
import Data.Dynamic (Dynamic, toDyn)
import Data.Foldable (for_)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE

import Wall.Brick (Brick (..), BrickKey (..), UniqueKey (..), UniquePart (..), uniquesFor)
import Wall.Dependencies (BrickId (..), DependencyError (..), HasDependencies (..), SlotArity (..))
import Wall.Layout (Laid (..), Layout (..))
import Wall.Load (Loaded (..), loadLayout)
import Wall.Registry (BrickRegistry, typeName)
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
  | RunCauseDuplicateUnique Text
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
        , "expected" .= typeName expected
        , "actual" .= typeName actual
        ]
    RunCauseDependency (SlotArityMismatch slot expected) ->
      object
        [ "kind" .= ("dependency" :: Text)
        , "problem" .= ("slot arity mismatch" :: Text)
        , "slot" .= slot
        , "expected" .= arityText expected
        ]
    RunCauseValidation errors ->
      object ["kind" .= ("validation" :: Text), "errors" .= errors]
    RunCauseDuplicateUnique earlier ->
      object ["kind" .= ("unique" :: Text), "problem" .= ("duplicate unique key" :: Text), "duplicates" .= earlier]
    RunCauseBrick cause ->
      object ["kind" .= ("brick" :: Text), "error" .= cause]

describeRunError :: RunError -> Text
describeRunError RunError {runErrorId, runErrorBrick, runErrorCause} =
  runErrorId <> " (" <> brickKeyText runErrorBrick <> "): " <> describeCause runErrorCause
  where
    describeCause = \case
      RunCauseDependency (MissingSlot slot) -> "missing dependency slot " <> slot
      RunCauseDependency (SlotTypeMismatch slot _ _) -> "dependency slot " <> slot <> " has the wrong type"
      RunCauseDependency (SlotArityMismatch slot expected) ->
        "dependency slot " <> slot <> " expected " <> arityText expected
      RunCauseValidation errors -> "validation failed: " <> compact (toJSON errors)
      RunCauseDuplicateUnique earlier -> "duplicate unique key (already created by " <> earlier <> ")"
      RunCauseBrick cause -> "brick failed: " <> compact cause
    compact = TL.toStrict . TLE.decodeUtf8 . encode

arityText :: SlotArity -> Text
arityText = \case
  SlotOne -> "one brick"
  SlotMany -> "a list of bricks"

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
  { runLogLayout :: Text
  , runLogRecords :: [RunRecord]
  , runLogFailure :: Maybe RunError
  }
  deriving stock (Show, Eq)

instance ToJSON RunLog where
  toJSON RunLog {runLogLayout, runLogRecords, runLogFailure} =
    object
      [ "layout" .= runLogLayout
      , "records" .= runLogRecords
      , "failure" .= runLogFailure
      ]

data RunReport = RunReport
  { reportLog :: RunLog
  , reportPrefix :: Maybe Layout
  }
  deriving stock (Show, Eq)

runLayout :: (Monad m) => BrickRegistry env -> env m -> Value -> m (Either (NonEmpty Text) RunReport)
runLayout registry environment value = case loadLayout registry value of
  Left errors -> pure (Left errors)
  Right loaded -> do
    outcome <- runLoaded environment loaded
    pure (Right (RunReport (logOf outcome) (prefixOf outcome)))
  where
    name = case fromJSON value of
      Success layout -> layoutName layout
      Error _ -> ""
    logOf outcome =
      RunLog
        { runLogLayout = name
        , runLogRecords = runRecords outcome
        , runLogFailure = runFailure outcome
        }
    prefixOf outcome = case (runFailure outcome, fromJSON value) of
      (Just _, Success layout) ->
        let committed = Set.fromList (map recordId (runRecords outcome))
         in Just layout {layoutLaid = filter (\laid -> Set.member (laidId laid) committed) (layoutLaid layout)}
      _ -> Nothing

data RunnerOutput = RunnerOutput
  { runnerOutputValue :: Value
  , runnerOutputDynamic :: Dynamic
  }

data RunnerState = RunnerState
  { runnerOutputs :: Map BrickId RunnerOutput
  , runnerRecords :: [RunRecord]
  , runnerUniques :: Map (BrickKey, [Value]) Text
  }

runLoaded :: (Monad m) => env m -> [Loaded env] -> m RunOutcome
runLoaded environment = go (RunnerState Map.empty [] Map.empty)
  where
    go state [] = pure (RunOutcome (reverse (runnerRecords state)) Nothing)
    go state (loaded : rest) =
      runBrick environment state loaded >>= \case
        Left failure ->
          pure (RunOutcome (reverse (runnerRecords state)) (Just failure))
        Right state' -> go state' rest

runBrick :: (Monad m) => env m -> RunnerState -> Loaded env -> m (Either RunError RunnerState)
runBrick environment state Loaded {loadedId, loadedBrick, loadedInput, loadedDependencies, loadedCapability} =
  runExceptT $ do
    dynamics <- orFail RunCauseDependency (Map.traverseWithKey resolveSlot loadedDependencies)
    dependencies <- orFail RunCauseDependency (buildDependencies dynamics)
    orFail
      (RunCauseValidation . fmap toJSON)
      (getValidation (brickInputValidation loadedBrick loadedInput))
    uniqueKeys <- orFail RunCauseDependency (uniquesFor loadedBrick loadedInput loadedDependencies)
    let resolved = nub (map resolveKey uniqueKeys)
    for_ resolved $ \key ->
      for_ (Map.lookup (brickKey loadedBrick, key) (runnerUniques state)) $ \earlier ->
        throwE (runError (RunCauseDuplicateUnique earlier))
    built <- lift (brickBuild loadedBrick (loadedCapability environment) loadedInput dependencies)
    output <- orFail (RunCauseBrick . toJSON) built
    pure (record resolved (RunnerOutput (toJSON output) (toDyn output)))
  where
    runError = RunError loadedId (brickKey loadedBrick)

    resolveKey (UniqueKey parts) = map resolvePart (NE.toList parts)

    resolvePart = \case
      UniqueInput text -> String text
      UniqueDependency target -> maybe Null runnerOutputValue (Map.lookup target (runnerOutputs state))

    orFail :: (Monad n) => (x -> RunCause) -> Either x a -> ExceptT RunError n a
    orFail cause = withExceptT (runError . cause) . except

    resolveSlot slot =
      traverse $ \target -> case Map.lookup target (runnerOutputs state) of
        Nothing -> Left (MissingSlot slot)
        Just found -> Right (runnerOutputDynamic found)

    record resolved output =
      state
        { runnerOutputs = Map.insert (BrickId loadedId) output (runnerOutputs state)
        , runnerUniques =
            foldr
              (\key -> Map.insert (brickKey loadedBrick, key) loadedId)
              (runnerUniques state)
              resolved
        , runnerRecords =
            RunRecord
              { recordId = loadedId
              , recordBrick = brickKey loadedBrick
              , recordInput = toJSON loadedInput
              , recordOutput = runnerOutputValue output
              }
              : runnerRecords state
        }
