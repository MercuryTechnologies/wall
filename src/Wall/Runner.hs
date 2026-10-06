module Wall.Runner (
  RunError (..),
  RunCause (..),
  RunOutcome (..),
  runLoaded,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (except, runExceptT, throwE, withExceptT)
import Data.Aeson (ToJSON (..), Value)
import Data.Dynamic (Dynamic, toDyn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

import Wall.Brick (Brick (..), BrickKey, UniqueKey)
import Wall.Dependencies (BrickId (..), DependencyError (..), HasDependencies (..))
import Wall.Load (Loaded (..))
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

data RunOutcome = RunOutcome
  { runCommitted :: Map BrickId Value
  , runFailure :: Maybe RunError
  }
  deriving stock (Show, Eq)

data RunnerOutput = RunnerOutput
  { runnerOutputValue :: Value
  , runnerOutputDynamic :: Dynamic
  }

data RunnerState = RunnerState
  { runnerOutputs :: Map BrickId RunnerOutput
  , runnerUniques :: Map (BrickKey, UniqueKey) (BrickId, Value, RunnerOutput)
  }

runLoaded :: [Loaded] -> IO RunOutcome
runLoaded = go (RunnerState Map.empty Map.empty)
  where
    go state [] = pure (RunOutcome (Map.map runnerOutputValue (runnerOutputs state)) Nothing)
    go state (loaded : rest) =
      runBrick state loaded >>= \case
        Left failure ->
          pure (RunOutcome (Map.map runnerOutputValue (runnerOutputs state)) (Just failure))
        Right state' -> go state' rest

runBrick :: RunnerState -> Loaded -> IO (Either RunError RunnerState)
runBrick state Loaded {loadedId, loadedBrick, loadedInput, loadedDependencies, loadedCreateIO} =
  runExceptT $ case existingUnique of
    Just (uniqueKey, existingId, storedInputs, output)
      | storedInputs == toJSON loadedInput ->
          pure state {runnerOutputs = Map.insert (BrickId loadedId) output (runnerOutputs state)}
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

    commitFresh output =
      RunnerState
        { runnerOutputs = Map.insert (BrickId loadedId) output (runnerOutputs state)
        , runnerUniques = case brickUniqueBy loadedBrick loadedInput of
            Nothing -> runnerUniques state
            Just uniqueKey ->
              Map.insert
                (brickKey loadedBrick, uniqueKey)
                (BrickId loadedId, toJSON loadedInput, output)
                (runnerUniques state)
        }
