-- | Plans built in Haskell, paired with typed outputs read from bricks.
module Wall.Layout (
  Layout (..),
  Outputs,
  OutputRoot (..),
  OutputsProblem (..),
  outputsRoots,
  readOutputs,
  unscopeOutputs,
  output,
  noOutput,
  describeOutputsProblem,
) where

import Data.Aeson (ToJSON (..))
import Data.Containers.ListUtils (nubOrdOn)
import Data.Dynamic (Dynamic, dynTypeRep, fromDynamic)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep (..), TypeRep, typeRep)

import Wall.Dependencies (BrickId (..), BrickReference (..), Unscoped)
import Wall.Plan (Plan)
import Wall.Registry (typeName)
import Wall.Validation (Validation (..), failure)

-- | Why outputs cannot be read or do not match a plan.
data OutputsProblem
  = -- | The brick is not in the plan.
    OutputsUnknownBrick BrickId
  | -- | Brick id, expected type, actual type.
    OutputsTypeMismatch BrickId SomeTypeRep SomeTypeRep
  deriving stock (Show, Eq)

-- | A brick whose output is read, with the type that output is expected to have.
data OutputRoot = OutputRoot
  { outputRootBrick :: BrickId
  , outputRootRep :: SomeTypeRep
  }
  deriving stock (Show, Eq)

{- | Typed values handed back after a run, read from bricks.
Combine several with 'Applicative'.
-}
data Outputs s t = Outputs
  { outputsRoots :: [OutputRoot]
  -- ^ The bricks these outputs read.
  , outputsRead :: Map BrickId Dynamic -> Validation (NonEmpty OutputsProblem) t
  }

type role Outputs nominal representational

instance Functor (Outputs s) where
  fmap function (Outputs roots reader) = Outputs roots (fmap function . reader)

instance Applicative (Outputs s) where
  pure value = Outputs [] (const (pure value))
  Outputs leftRoots leftRead <*> Outputs rightRoots rightRead =
    Outputs (nubOrdOn (\root -> (outputRootBrick root, outputRootRep root)) (leftRoots <> rightRoots)) (\found -> leftRead found <*> rightRead found)

{- | A plan built in Haskell plus the outputs to return; encodes to JSON as its plan.
Building a layout does not run anything.
-}
data Layout t = Layout
  { layoutPlan :: Plan
  , layoutOutputs :: Outputs Unscoped t
  }

instance ToJSON (Layout t) where
  toJSON = toJSON . layoutPlan

-- | Reads typed values from a map of brick id to dynamic value.
readOutputs :: Outputs s t -> Map BrickId Dynamic -> Either (NonEmpty OutputsProblem) t
readOutputs outputs = getValidation . outputsRead outputs

-- | Forgets the scope, giving 'Unscoped' outputs.
unscopeOutputs :: Outputs s t -> Outputs Unscoped t
unscopeOutputs (Outputs roots reader) = Outputs roots reader

-- | Returns a brick's output.
output :: forall s o. (Typeable o) => BrickReference s o -> Outputs s o
output (BrickReference brickId) =
  Outputs
    [OutputRoot brickId (SomeTypeRep wanted)]
    ( \found -> case Map.lookup brickId found of
        Nothing -> failure (OutputsUnknownBrick brickId)
        Just dynamic -> case fromDynamic dynamic of
          Just value -> pure value
          Nothing -> failure (OutputsTypeMismatch brickId (SomeTypeRep wanted) (dynTypeRep dynamic))
    )
  where
    wanted :: TypeRep o
    wanted = typeRep

-- | Returns @()@ and reads no bricks.
noOutput :: Outputs s ()
noOutput = pure ()

-- | Renders a problem as text.
describeOutputsProblem :: OutputsProblem -> Text
describeOutputsProblem = \case
  OutputsUnknownBrick (BrickId identifier) -> "brick " <> identifier <> ": unknown brick id"
  OutputsTypeMismatch (BrickId identifier) expected actual ->
    "brick "
      <> identifier
      <> ": expected "
      <> typeName expected
      <> ", brick produces "
      <> typeName actual
