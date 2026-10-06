module Wall.Dependencies (
  BrickId (..),
  BrickRef (..),
  Mortar (..),
  Dependencies,
  mkDependenciesUnchecked,
  mortarOf,
  mortarTargets,
  someRep,
  mkText,
  HasDependencies (..),
  DependencyError (..),
  fieldAt,
  noDependencies,
  Proxy (..),
) where

import Data.Dynamic (Dynamic, dynTypeRep, fromDynamic)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep (..), TypeRep, typeRep)

newtype BrickId = BrickId {brickIdText :: Text}
  deriving stock (Show, Eq, Ord)

newtype BrickRef a = BrickRef BrickId

data Mortar = Mortar {mortarTarget :: BrickId, mortarRep :: SomeTypeRep}
  deriving stock (Show, Eq)

newtype Dependencies d = Dependencies (Map Text Mortar)

mkDependenciesUnchecked :: [(Text, Mortar)] -> Dependencies d
mkDependenciesUnchecked = Dependencies . Map.fromList

mortarOf :: forall a. (Typeable a) => BrickRef a -> Mortar
mortarOf (BrickRef brickId) = Mortar brickId (SomeTypeRep (typeRep :: TypeRep a))

mortarTargets :: Dependencies d -> Map Text Text
mortarTargets (Dependencies mortars) = Map.map (brickIdText . mortarTarget) mortars

someRep :: forall a. (Typeable a) => Proxy a -> SomeTypeRep
someRep _ = SomeTypeRep (typeRep :: TypeRep a)

mkText :: String -> Text
mkText = T.pack

class HasDependencies d where
  dependencyFields :: Proxy d -> [(Text, SomeTypeRep)]
  buildDependencies :: Map Text Dynamic -> Either DependencyError d

data DependencyError
  = MissingSlot Text
  | SlotTypeMismatch Text SomeTypeRep SomeTypeRep
  deriving stock (Show, Eq)

fieldAt :: forall a. (Typeable a) => Text -> Map Text Dynamic -> Either DependencyError a
fieldAt slot dependenciesMap = case Map.lookup slot dependenciesMap of
  Nothing -> Left (MissingSlot slot)
  Just dynamicValue -> case fromDynamic dynamicValue of
    Just value -> Right value
    Nothing ->
      Left
        ( SlotTypeMismatch
            slot
            (SomeTypeRep (typeRep :: TypeRep a))
            (dynTypeRep dynamicValue)
        )

noDependencies :: Dependencies ()
noDependencies = Dependencies Map.empty

instance HasDependencies () where
  dependencyFields _ = []
  buildDependencies _ = Right ()
