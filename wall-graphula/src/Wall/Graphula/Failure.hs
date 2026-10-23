-- | Failures reported by a generation run.
module Wall.Graphula.Failure (
  GenerationFailure (..),
) where

import Control.Exception (Exception)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text qualified as T
import Data.Typeable (TypeRep)
import Wall (DependencyError, OutputsProblem, describeOutputsProblem)

-- | Why a run stopped; returned in the result rather than thrown.
data GenerationFailure
  = -- | No generated input satisfied the constraints within the attempt limit.
    GenerationFailureMaxAttemptsToConstrain TypeRep
  | -- | Every insert attempt failed.
    GenerationFailureMaxAttemptsToInsert TypeRep
  | -- | The entity's dependencies could not be resolved.
    GenerationFailureDependencies TypeRep DependencyError
  | -- | The program's outputs could not be read back.
    GenerationFailureOutputs (NonEmpty OutputsProblem)
  deriving stock (Eq)

instance Show GenerationFailure where
  show = \case
    GenerationFailureMaxAttemptsToConstrain representation ->
      "Failed to satisfy constraints in specified number of attempts: " <> show representation
    GenerationFailureMaxAttemptsToInsert representation ->
      "Failed to insert in specified number of attempts: " <> show representation
    GenerationFailureDependencies representation problem ->
      "Failed to resolve dependencies of " <> show representation <> ": " <> show problem
    GenerationFailureOutputs problems ->
      "Failed to read outputs: " <> show (map (T.unpack . describeOutputsProblem) (toList problems))

instance Exception GenerationFailure
