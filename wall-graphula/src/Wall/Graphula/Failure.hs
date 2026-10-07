module Wall.Graphula.Failure (
  GenerationFailure (..),
) where

import Control.Exception (Exception)
import Data.Typeable (TypeRep)
import Wall (DependencyError)

data GenerationFailure
  = GenerationFailureMaxAttemptsToConstrain TypeRep
  | GenerationFailureMaxAttemptsToInsert TypeRep
  | GenerationFailureDependencies TypeRep DependencyError
  deriving stock (Eq)

instance Show GenerationFailure where
  show = \case
    GenerationFailureMaxAttemptsToConstrain representation ->
      "Failed to satisfy constraints in specified number of attempts: " <> show representation
    GenerationFailureMaxAttemptsToInsert representation ->
      "Failed to insert in specified number of attempts: " <> show representation
    GenerationFailureDependencies representation problem ->
      "Failed to resolve dependencies of " <> show representation <> ": " <> show problem

instance Exception GenerationFailure
