module Wall.Layout (
  Layout (..),
  Outputs,
  OutputsProblem (..),
  outputsRoots,
  readOutputs,
  output,
  root,
  noOutput,
  describeOutputsProblem,
) where

import Data.Aeson (ToJSON (..))
import Data.Dynamic (Dynamic, dynTypeRep, fromDynamic)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep (..), TypeRep, typeRep)

import Wall.Dependencies (BrickId (..), BrickReference (..))
import Wall.Plan (Plan)
import Wall.Registry (typeName)
import Wall.Validation (Validation (..), failure)

data OutputsProblem
  = OutputsUnknownRoot Text
  | OutputsTypeMismatch Text SomeTypeRep SomeTypeRep
  deriving stock (Show, Eq)

data Outputs t = Outputs
  { outputsRoots :: [(Text, SomeTypeRep)]
  , outputsRead :: Map BrickId Dynamic -> Validation (NonEmpty OutputsProblem) t
  }

instance Functor Outputs where
  fmap function (Outputs roots reader) = Outputs roots (fmap function . reader)

instance Applicative Outputs where
  pure value = Outputs [] (const (pure value))
  Outputs leftRoots leftRead <*> Outputs rightRoots rightRead =
    Outputs (nub (leftRoots <> rightRoots)) (\found -> leftRead found <*> rightRead found)

data Layout t = Layout
  { layoutPlan :: Plan
  , layoutOutputs :: Outputs t
  }

instance ToJSON (Layout t) where
  toJSON = toJSON . layoutPlan

readOutputs :: Outputs t -> Map BrickId Dynamic -> Either (NonEmpty OutputsProblem) t
readOutputs outputs = getValidation . outputsRead outputs

root :: forall o. (Typeable o) => Text -> Outputs o
root identifier =
  Outputs
    [(identifier, SomeTypeRep wanted)]
    ( \found -> case Map.lookup (BrickId identifier) found of
        Nothing -> failure (OutputsUnknownRoot identifier)
        Just dynamic -> case fromDynamic dynamic of
          Just value -> pure value
          Nothing -> failure (OutputsTypeMismatch identifier (SomeTypeRep wanted) (dynTypeRep dynamic))
    )
  where
    wanted :: TypeRep o
    wanted = typeRep

output :: (Typeable o) => BrickReference o -> Outputs o
output (BrickReference (BrickId identifier)) = root identifier

noOutput :: Outputs ()
noOutput = pure ()

describeOutputsProblem :: OutputsProblem -> Text
describeOutputsProblem = \case
  OutputsUnknownRoot identifier -> "root " <> identifier <> ": unknown brick id"
  OutputsTypeMismatch identifier expected actual ->
    "root "
      <> identifier
      <> ": expected "
      <> typeName expected
      <> ", brick produces "
      <> typeName actual
