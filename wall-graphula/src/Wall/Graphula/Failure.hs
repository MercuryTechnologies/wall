module Wall.Graphula.Failure (
  GenerationFailure (..),
) where

import Control.Exception (Exception)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text qualified as T
import Data.Typeable (TypeRep)
import Wall (DependencyError, OutputsProblem, describeOutputsProblem)

data GenerationFailure
  = GenerationFailureMaxAttemptsToConstrain TypeRep
  | GenerationFailureMaxAttemptsToInsert TypeRep
  | GenerationFailureDependencies TypeRep DependencyError
  | GenerationFailureOutputs (NonEmpty OutputsProblem)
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
