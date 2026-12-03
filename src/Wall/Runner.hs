{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Executes loaded plans with masons and reports what ran.
module Wall.Runner (
  RunError (..),
  RunCause (..),
  RunOutcome (..),
  RunRecord (..),
  RunLog (..),
  RunReport (..),
  runCommitted,
  RunFailure (..),
  run,
  runWith,
  runLoaded,
  runLoadedBricks,
  runPlan,
  runPlanFor,
  runLayout,
  runLayoutFor,
  describeRunError,
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, except, runExceptT, throwE, withExceptT)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import Data.Containers.ListUtils (nubOrd)
import Data.Dynamic (Dynamic, toDyn)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (cast)

import Wall.Brick (Brick (..), BrickKey (..), UniqueKey (..), UniquePart (..), uniquesFor)
import Wall.Dependencies (Bond, BrickId (..), DependencyError (..), HasDependencies (..), SlotArity (..))
import Wall.Layout (Layout (..), OutputsProblem, readOutputs)
import Wall.Load (LoadFailure (..), Loaded, LoadedBrick (..), load, loadPlan, loadedBricks, loadedOutputs, loadedPlan)
import Wall.Masons (Backend (..), Masons, SomeMason (..), masonFor)
import Wall.Plan (Laid (..), Plan (..))
import Wall.Registry (IsRegistry (..), Registry, typeName)
import Wall.Validation (getValidation)

-- | The first brick failure of a run.
data RunError = RunError
  { runErrorId :: Text
  , runErrorBrick :: BrickKey
  , runErrorCause :: RunCause
  }
  deriving stock (Show, Eq)

-- | Why a brick failed.
data RunCause
  = -- | Its dependencies could not be resolved.
    RunCauseDependency DependencyError
  | -- | Input validation failed; it runs again before the mason.
    RunCauseValidation (NonEmpty Text)
  | -- | A unique key was already created by the named earlier brick.
    RunCauseDuplicateUnique Text
  | -- | No mason was supplied for the brick.
    RunCauseMissingMason
  | -- | The supplied mason does not accept the brick's input or dependencies.
    RunCauseMasonMismatch
  | -- | The mason returned a domain failure message.
    RunCauseBrick Text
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
    RunCauseMissingMason ->
      object ["kind" .= ("mason" :: Text), "problem" .= ("no mason supplied for this brick" :: Text)]
    RunCauseMasonMismatch ->
      object ["kind" .= ("mason" :: Text), "problem" .= ("mason does not accept this brick's input or dependencies" :: Text)]
    RunCauseBrick cause ->
      object ["kind" .= ("brick" :: Text), "error" .= cause]

-- | Renders a run error as one line of text.
describeRunError :: RunError -> Text
describeRunError RunError {runErrorId, runErrorBrick, runErrorCause} =
  runErrorId <> " (" <> brickKeyText runErrorBrick <> "): " <> describeCause runErrorCause
  where
    describeCause = \case
      RunCauseDependency (MissingSlot slot) -> "missing dependency slot " <> slot
      RunCauseDependency (SlotTypeMismatch slot _ _) -> "dependency slot " <> slot <> " has the wrong type"
      RunCauseDependency (SlotArityMismatch slot expected) ->
        "dependency slot " <> slot <> " expected " <> arityText expected
      RunCauseValidation errors -> "validation failed: " <> T.intercalate "; " (NE.toList errors)
      RunCauseDuplicateUnique earlier -> "duplicate unique key (already created by " <> earlier <> ")"
      RunCauseMissingMason -> "no mason supplied for this brick"
      RunCauseMasonMismatch -> "mason does not accept this brick's input or dependencies"
      RunCauseBrick cause -> "brick failed: " <> cause

arityText :: SlotArity -> Text
arityText = \case
  SlotOne -> "one brick"
  SlotMany -> "a list of bricks"

-- | A successful brick's id, key, input and output.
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

{- | What a run did: successful records and the failure that stopped it, if any.
Execution stops at the first failure and earlier effects are not rolled back.
-}
data RunOutcome = RunOutcome
  { runRecords :: [RunRecord]
  -- ^ Successful bricks in execution order.
  , runFailure :: Maybe RunError
  }
  deriving stock (Show, Eq)

-- | Outputs of the successful bricks, by brick id.
runCommitted :: RunOutcome -> Map BrickId Value
runCommitted outcome =
  Map.fromList (map (\record -> (BrickId (recordId record), recordOutput record)) (runRecords outcome))

-- | The plan name, each successful brick's record, and the failure if any.
data RunLog = RunLog
  { runLogPlan :: Text
  , runLogRecords :: [RunRecord]
  , runLogFailure :: Maybe RunError
  }
  deriving stock (Show, Eq)

instance ToJSON RunLog where
  toJSON RunLog {runLogPlan, runLogRecords, runLogFailure} =
    object
      [ "plan" .= runLogPlan
      , "records" .= runLogRecords
      , "failure" .= runLogFailure
      ]

-- | The log of a run.
data RunReport = RunReport
  { reportLog :: RunLog
  , reportPartial :: Maybe Plan
  -- ^ After a failure, a plan of the successful entries only; replaying it is not a checkpoint that skips work.
  }
  deriving stock (Show, Eq)

-- | Why a run did not produce a value.
data RunFailure
  = -- | The plan did not load; nothing ran.
    RunLoadFailed (NonEmpty Text)
  | -- | A brick failed; see @runLogFailure (reportLog report)@.
    RunBricksFailed RunReport
  | -- | A layout's output names an unknown brick or the wrong type.
    RunOutputsMismatch (NonEmpty OutputsProblem)
  deriving stock (Show, Eq)

-- | 'runPlan' for a @Layout@.
runLayout :: (Monad m) => Registry app -> Masons app m -> Layout t -> m (Either RunFailure (t, RunReport))
runLayout registry masons layout = case load registry layout of
  Left failure -> pure (Left (loadFailure failure))
  Right loaded -> run masons loaded

-- | 'runLayout' using the registry and masons record tied to @app@.
runLayoutFor ::
  forall app m t.
  (IsRegistry app, Monad m) =>
  MasonsOf app m ->
  Layout t ->
  m (Either RunFailure (t, RunReport))
runLayoutFor masons = runLayout (registryOf @app) (masonsOf @app masons)

-- | Loads a plan and runs it.
runPlan :: (Monad m) => Registry app -> Masons app m -> Plan -> m (Either RunFailure RunReport)
runPlan registry masons plan = case loadPlan registry plan of
  Left errors -> pure (Left (RunLoadFailed errors))
  Right loaded -> fmap snd <$> run masons loaded

-- | 'runPlan' using the registry and masons record tied to @app@.
runPlanFor ::
  forall app m.
  (IsRegistry app, Monad m) =>
  MasonsOf app m ->
  Plan ->
  m (Either RunFailure RunReport)
runPlanFor masons = runPlan (registryOf @app) (masonsOf @app masons)

-- | Runs a loaded plan on the given backend.
runWith :: Backend app -> Loaded app t -> IO (Either RunFailure (t, RunReport))
runWith (Backend masons lower) loaded = lower (run masons loaded)

loadFailure :: LoadFailure -> RunFailure
loadFailure = \case
  LoadInvalid errors -> RunLoadFailed errors
  LoadOutputsMismatch problems -> RunOutputsMismatch problems

{- | Runs a loaded plan and reads its outputs, stopping at the first brick failure.
Exceptions thrown by masons propagate; a mason reports a domain failure by returning 'Left'.
-}
run :: (Monad m) => Masons app m -> Loaded app t -> m (Either RunFailure (t, RunReport))
run masons loaded = do
  (outcome, found) <- runLoadedWith masons loaded
  let plan = loadedPlan loaded
      report = RunReport (logOf plan outcome) (partialOf plan outcome)
  pure $ case runFailure outcome of
    Just _ -> Left (RunBricksFailed report)
    Nothing ->
      case readOutputs (loadedOutputs loaded) found of
        Left problems -> Left (RunOutputsMismatch problems)
        Right value -> Right (value, report)
  where
    logOf plan outcome =
      RunLog
        { runLogPlan = planName plan
        , runLogRecords = runRecords outcome
        , runLogFailure = runFailure outcome
        }
    partialOf plan outcome = case runFailure outcome of
      Just _ ->
        let committed = Set.fromList (map recordId (runRecords outcome))
         in Just
              plan
                { planLaid = filter (\laid -> Set.member (laidId laid) committed) (planLaid plan)
                }
      Nothing -> Nothing

data RunnerOutput = RunnerOutput
  { runnerOutputValue :: Value
  , runnerOutputDynamic :: Dynamic
  }

data RunnerState = RunnerState
  { runnerOutputs :: Map BrickId RunnerOutput
  , runnerRecords :: [RunRecord]
  , runnerUniques :: Map (BrickKey, [Value]) Text
  }

-- | Runs a loaded plan, returning its records and any failure without reading outputs.
runLoaded :: (Monad m) => Masons app m -> Loaded app t -> m RunOutcome
runLoaded masons loaded = runLoadedBricks masons (loadedBricks loaded)

-- | Like 'runLoaded' but over a list of loaded bricks.
runLoadedBricks :: (Monad m) => Masons app m -> [LoadedBrick] -> m RunOutcome
runLoadedBricks masons entries = fst <$> runEntries masons entries

runLoadedWith :: (Monad m) => Masons app m -> Loaded app t -> m (RunOutcome, Map BrickId Dynamic)
runLoadedWith masons loaded = runEntries masons (loadedBricks loaded)

runEntries :: (Monad m) => Masons app m -> [LoadedBrick] -> m (RunOutcome, Map BrickId Dynamic)
runEntries masons = go (RunnerState Map.empty [] Map.empty)
  where
    dynamics state = Map.map runnerOutputDynamic (runnerOutputs state)
    go state [] = pure (RunOutcome (reverse (runnerRecords state)) Nothing, dynamics state)
    go state (entry : rest) =
      runBrick masons state entry >>= \case
        Left failure ->
          pure (RunOutcome (reverse (runnerRecords state)) (Just failure), dynamics state)
        Right state' -> go state' rest

buildFor :: (HasDependencies d) => Brick i d o -> Map Text (Bond Dynamic) -> Either DependencyError d
buildFor _ = buildDependencies

runBrick :: (Monad m) => Masons app m -> RunnerState -> LoadedBrick -> m (Either RunError RunnerState)
runBrick masons state LoadedBrick {loadedId, loadedBrick, loadedInput, loadedDependencies} =
  runExceptT $ do
    dynamics <- orFail RunCauseDependency (Map.traverseWithKey resolveSlot loadedDependencies)
    dependencies <- orFail RunCauseDependency (buildFor loadedBrick dynamics)
    orFail
      RunCauseValidation
      (getValidation (brickInputValidation loadedBrick loadedInput))
    uniqueKeys <- orFail RunCauseDependency (uniquesFor loadedBrick loadedInput loadedDependencies)
    let resolved = nubOrd (map resolveKey uniqueKeys)
    for_ resolved $ \key ->
      for_ (Map.lookup (brickKey loadedBrick, key) (runnerUniques state)) $ \earlier ->
        throwE (runError (RunCauseDuplicateUnique earlier))
    case masonFor (brickKey loadedBrick) masons of
      Nothing ->
        throwE (runError RunCauseMissingMason)
      Just (SomeMason handler) -> case (cast loadedInput, cast dependencies) of
        (Just input, Just handlerDependencies) -> do
          built <- lift (handler input handlerDependencies)
          output <- orFail RunCauseBrick built
          pure (record resolved (RunnerOutput (toJSON output) (toDyn output)))
        _ ->
          throwE (runError RunCauseMasonMismatch)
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
