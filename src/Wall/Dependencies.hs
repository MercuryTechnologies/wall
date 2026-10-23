{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Typed references between bricks and the machinery describing their dependency slots.
module Wall.Dependencies (
  BrickId (..),
  BrickReference (..),
  Unscoped,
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

-- | The id of a laid brick in a plan (@b0@, @b1@, ...), unique within a plan.
newtype BrickId = BrickId {brickIdText :: Text}
  deriving stock (Show, Eq, Ord)

{- | A typed reference to a laid brick. The scope @s@ is quantified by the layout functions like 'Control.Monad.ST.ST',
so a reference cannot leave its layout; @a@ is the brick's output type.
Both roles are nominal, so 'Data.Coerce.coerce' cannot change either. The constructor is not exported from @Wall@; use @unsafeReference@.
-}
newtype BrickReference s a = BrickReference BrickId

type role BrickReference nominal nominal

{- | The fixed scope used outside a @forall s.@ block: stored layouts and outputs,
references rebuilt from plan data, and uniqueness checks.
-}
data Unscoped

-- | A dependency target brick id with the type representation of its output.
data Mortar = Mortar {mortarTarget :: BrickId, mortarRep :: SomeTypeRep}
  deriving stock (Show, Eq)

-- | A single dependency or a list of them; as JSON, a single is an id and a list is an array of ids.
data Bond a
  = -- | One dependency.
    Single a
  | -- | A list of dependencies.
    Course [a]
  deriving stock (Show, Eq, Functor, Foldable, Traversable)

instance (ToJSON a) => ToJSON (Bond a) where
  toJSON = \case
    Single target -> toJSON target
    Course targets -> toJSON targets

instance (FromJSON a) => FromJSON (Bond a) where
  parseJSON = \case
    value@(Array _) -> Course <$> parseJSON value
    value -> Single <$> parseJSON value

-- | All targets of a bond, as a list.
bondTargets :: Bond a -> [a]
bondTargets = \case
  Single target -> [target]
  Course targets -> targets

-- | Whether a slot holds one dependency or many.
data SlotArity = SlotOne | SlotMany
  deriving stock (Show, Eq)

-- | A slot's arity and output type representation.
data Slot = Slot {slotArity :: SlotArity, slotRep :: SomeTypeRep}
  deriving stock (Show, Eq)

-- | The named dependency slots of a brick, as targets with output type representations.
newtype Dependencies d = Dependencies (Map Text (Bond Mortar))

-- | Builds dependencies from slot names and bonds without checking them against @d@.
mkDependenciesUnchecked :: [(Text, Bond Mortar)] -> Dependencies d
mkDependenciesUnchecked = Dependencies . Map.fromList

-- | The mortar for a reference, using the output type of the brick.
mortarOf :: forall s a. (Typeable a) => BrickReference s a -> Mortar
mortarOf (BrickReference brickId) = Mortar brickId (SomeTypeRep (typeRep :: TypeRep a))

-- | A single-slot bond for one reference.
bondOne :: (Typeable a) => BrickReference s a -> Bond Mortar
bondOne = Single . mortarOf

-- | A list-slot bond for several references.
bondMany :: (Typeable a) => [BrickReference s a] -> Bond Mortar
bondMany = Course . map mortarOf

-- | The target brick ids per slot name, without type representations.
mortarTargets :: Dependencies d -> Map Text (Bond Text)
mortarTargets (Dependencies mortars) = Map.map (fmap (brickIdText . mortarTarget)) mortars

-- | The type representation of @a@.
someRep :: forall a. (Typeable a) => Proxy a -> SomeTypeRep
someRep _ = SomeTypeRep (typeRep :: TypeRep a)

-- | Packs a @String@ into 'Text'.
mkText :: String -> Text
mkText = T.pack

{- | Describes the named dependency slots of a brick.
The four slot descriptions must agree; the compiler does not check it, lint or run does. Prefer @deriveDependencies@.
-}
class HasDependencies d where
  -- | The record of references passed to @lay@, scoped by @s@.
  type References d s

  -- | References to the named slots.
  toDependencies :: References d s -> Dependencies d

  -- | Inverse of 'toDependencies': rebuilds references from slots; used to evaluate @uniqueBy@.
  dependencyReferences :: Proxy d -> Map Text (Bond BrickId) -> Either DependencyError (References d Unscoped)

  -- | Slot name, arity and output type; used by lint and catalog.
  dependencyFields :: Proxy d -> [(Text, Slot)]

  -- | Reads resolved outputs back into the record.
  buildDependencies :: Map Text (Bond Dynamic) -> Either DependencyError d

-- | Why a slot could not be read.
data DependencyError
  = -- | The named slot is absent.
    MissingSlot Text
  | -- | Slot name, expected type, actual type.
    SlotTypeMismatch Text SomeTypeRep SomeTypeRep
  | -- | Slot name and the arity that was expected.
    SlotArityMismatch Text SlotArity
  deriving stock (Show, Eq)

-- | Reads one slot from resolved outputs; reports a 'DependencyError' for a missing slot, arity mismatch or type mismatch.
fieldAt :: forall a. (Typeable a) => Text -> Map Text (Bond Dynamic) -> Either DependencyError a
fieldAt slot dependenciesMap = case Map.lookup slot dependenciesMap of
  Nothing -> Left (MissingSlot slot)
  Just (Single dynamicValue) -> fromDynamicAt slot dynamicValue
  Just (Course _) -> Left (SlotArityMismatch slot SlotOne)

-- | Reads a list slot from resolved outputs; reports a 'DependencyError' for a missing slot, arity mismatch or type mismatch.
fieldsAt :: forall a. (Typeable a) => Text -> Map Text (Bond Dynamic) -> Either DependencyError [a]
fieldsAt slot dependenciesMap = case Map.lookup slot dependenciesMap of
  Nothing -> Left (MissingSlot slot)
  Just (Single _) -> Left (SlotArityMismatch slot SlotMany)
  Just (Course dynamicValues) ->
    traverse
      (\(index, dynamicValue) -> fromDynamicAt (slot <> "[" <> T.pack (show index) <> "]") dynamicValue)
      (zip [0 :: Int ..] dynamicValues)

-- | Reads one slot as a reference; reports a 'DependencyError' for a missing slot or arity mismatch.
referenceAt :: Text -> Map Text (Bond BrickId) -> Either DependencyError (BrickReference s a)
referenceAt slot references = case Map.lookup slot references of
  Nothing -> Left (MissingSlot slot)
  Just (Single brickId) -> Right (BrickReference brickId)
  Just (Course _) -> Left (SlotArityMismatch slot SlotOne)

-- | Reads a list slot as references; reports a 'DependencyError' for a missing slot or arity mismatch.
referencesAt :: Text -> Map Text (Bond BrickId) -> Either DependencyError [BrickReference s a]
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
  type References () s = ()
  toDependencies () = Dependencies Map.empty
  dependencyReferences _ _ = Right ()
  dependencyFields _ = []
  buildDependencies _ = Right ()
