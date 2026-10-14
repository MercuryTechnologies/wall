module Wall.Dependencies (
  BrickId (..),
  BrickReference (..),
  Mortar (..),
  Bond (..),
  bondTargets,
  Slot (..),
  SlotArity (..),
  Dependencies,
  mkDependenciesUnchecked,
  mortarOf,
  bondOne,
  bondMany,
  mortarTargets,
  someRep,
  mkText,
  HasDependencies (..),
  DependencyError (..),
  fieldAt,
  fieldsAt,
  referenceAt,
  referencesAt,
  Proxy (..),
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..))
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

newtype BrickReference a = BrickReference BrickId

data Mortar = Mortar {mortarTarget :: BrickId, mortarRep :: SomeTypeRep}
  deriving stock (Show, Eq)

data Bond a
  = Single a
  | Course [a]
  deriving stock (Show, Eq, Functor, Foldable, Traversable)

instance (ToJSON a) => ToJSON (Bond a) where
  toJSON = \case
    Single target -> toJSON target
    Course targets -> toJSON targets

instance (FromJSON a) => FromJSON (Bond a) where
  parseJSON = \case
    value@(Array _) -> Course <$> parseJSON value
    value -> Single <$> parseJSON value

bondTargets :: Bond a -> [a]
bondTargets = \case
  Single target -> [target]
  Course targets -> targets

data SlotArity = SlotOne | SlotMany
  deriving stock (Show, Eq)

data Slot = Slot {slotArity :: SlotArity, slotRep :: SomeTypeRep}
  deriving stock (Show, Eq)

newtype Dependencies d = Dependencies (Map Text (Bond Mortar))

mkDependenciesUnchecked :: [(Text, Bond Mortar)] -> Dependencies d
mkDependenciesUnchecked = Dependencies . Map.fromList

mortarOf :: forall a. (Typeable a) => BrickReference a -> Mortar
mortarOf (BrickReference brickId) = Mortar brickId (SomeTypeRep (typeRep :: TypeRep a))

bondOne :: (Typeable a) => BrickReference a -> Bond Mortar
bondOne = Single . mortarOf

bondMany :: (Typeable a) => [BrickReference a] -> Bond Mortar
bondMany = Course . map mortarOf

mortarTargets :: Dependencies d -> Map Text (Bond Text)
mortarTargets (Dependencies mortars) = Map.map (fmap (brickIdText . mortarTarget)) mortars

someRep :: forall a. (Typeable a) => Proxy a -> SomeTypeRep
someRep _ = SomeTypeRep (typeRep :: TypeRep a)

mkText :: String -> Text
mkText = T.pack

class HasDependencies d where
  type PositionalReference d
  positionalDependencies :: PositionalReference d -> Dependencies d
  dependencyReferences :: Proxy d -> Map Text (Bond BrickId) -> Either DependencyError (PositionalReference d)
  dependencyFields :: Proxy d -> [(Text, Slot)]
  buildDependencies :: Map Text (Bond Dynamic) -> Either DependencyError d

data DependencyError
  = MissingSlot Text
  | SlotTypeMismatch Text SomeTypeRep SomeTypeRep
  | SlotArityMismatch Text SlotArity
  deriving stock (Show, Eq)

fieldAt :: forall a. (Typeable a) => Text -> Map Text (Bond Dynamic) -> Either DependencyError a
fieldAt slot dependenciesMap = case Map.lookup slot dependenciesMap of
  Nothing -> Left (MissingSlot slot)
  Just (Single dynamicValue) -> fromDynamicAt slot dynamicValue
  Just (Course _) -> Left (SlotArityMismatch slot SlotOne)

fieldsAt :: forall a. (Typeable a) => Text -> Map Text (Bond Dynamic) -> Either DependencyError [a]
fieldsAt slot dependenciesMap = case Map.lookup slot dependenciesMap of
  Nothing -> Left (MissingSlot slot)
  Just (Single _) -> Left (SlotArityMismatch slot SlotMany)
  Just (Course dynamicValues) ->
    traverse
      (\(index, dynamicValue) -> fromDynamicAt (slot <> "[" <> T.pack (show index) <> "]") dynamicValue)
      (zip [0 :: Int ..] dynamicValues)

referenceAt :: Text -> Map Text (Bond BrickId) -> Either DependencyError (BrickReference a)
referenceAt slot references = case Map.lookup slot references of
  Nothing -> Left (MissingSlot slot)
  Just (Single brickId) -> Right (BrickReference brickId)
  Just (Course _) -> Left (SlotArityMismatch slot SlotOne)

referencesAt :: Text -> Map Text (Bond BrickId) -> Either DependencyError [BrickReference a]
referencesAt slot references = case Map.lookup slot references of
  Nothing -> Left (MissingSlot slot)
  Just (Single _) -> Left (SlotArityMismatch slot SlotMany)
  Just (Course brickIds) -> Right (map BrickReference brickIds)

fromDynamicAt :: forall a. (Typeable a) => Text -> Dynamic -> Either DependencyError a
fromDynamicAt label dynamicValue = case fromDynamic dynamicValue of
  Just value -> Right value
  Nothing ->
    Left
      ( SlotTypeMismatch
          label
          (SomeTypeRep (typeRep :: TypeRep a))
          (dynTypeRep dynamicValue)
      )

instance HasDependencies () where
  type PositionalReference () = ()
  positionalDependencies () = Dependencies Map.empty
  dependencyReferences _ _ = Right ()
  dependencyFields _ = []
  buildDependencies _ = Right ()
