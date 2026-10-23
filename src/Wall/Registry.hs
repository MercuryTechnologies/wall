{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Registries: the complete vocabulary of one application, with its catalog and type rendering.
module Wall.Registry (
  SomeBrick (..),
  Registry,
  RegistryProblem (..),
  IsRegistry (..),
  mkRegistry,
  someBrick,
  registryBricks,
  registryLookup,
  registryProblems,
  describeRegistryProblem,
  someBrickKey,
  someBrickOutputRep,
  brickDependencyFields,
  Catalog (..),
  CatalogEntry (..),
  CatalogUnique (..),
  catalogOf,
  typeName,
  slotTypeName,
  inputSkeleton,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), decodeStrict, object, (.=))
import Data.Bifunctor (second)
import Data.Kind (Type)
import Data.List (intercalate)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (TyCon, Typeable, splitTyConApp, tyConModule, tyConName)
import Type.Reflection (SomeTypeRep (..), TypeRep, typeRep)
import Wall.Brick (Brick (..), BrickKey (..), UniqueKey (..), UniquePart (..), uniquesFor)
import Wall.Dependencies (Bond (..), BrickId (..), HasDependencies (..), Slot (..), SlotArity (..))
import Wall.Json (deriveJsonWith, jsonKind, mapToValue, valueToMap)
import Wall.Masons (Masons)

{- | A brick with its input, dependencies and output types hidden.
The single constructor @SomeBrick@ wraps a 'Brick' together with the instances needed to load and run it.
-}
data SomeBrick
  = forall i d o.
    ( Typeable i
    , Typeable d
    , Typeable o
    , ToJSON i
    , FromJSON i
    , ToJSON o
    , HasDependencies d
    ) =>
    SomeBrick (Brick i d o)

-- | Hide a brick's types so it can be listed in a @Registry@.
someBrick ::
  (Typeable i, Typeable d, Typeable o, ToJSON i, FromJSON i, ToJSON o, HasDependencies d) =>
  Brick i d o ->
  SomeBrick
someBrick = SomeBrick

-- | The key of the wrapped brick.
someBrickKey :: SomeBrick -> BrickKey
someBrickKey (SomeBrick definition) = brickKey definition

-- | The type representation of the wrapped brick's output.
someBrickOutputRep :: SomeBrick -> SomeTypeRep
someBrickOutputRep (SomeBrick (_ :: Brick i d o)) = SomeTypeRep (typeRep :: TypeRep o)

{- | Every brick of one application, with no masons attached.
It can be built, printed as a catalog or used to lint without any resource; @app@ is a nominal tag.
-}
newtype Registry app = Registry [SomeBrick]

type role Registry nominal

-- | Ties an application tag to its registry and its masons record.
class IsRegistry app where
  -- | The record of masons, one per brick, for the monad @m@.
  type MasonsOf app :: (Type -> Type) -> Type

  -- | The registry for the tag.
  registryOf :: Registry app

  -- | Convert the masons record into a 'Masons' collection keyed by brick.
  masonsOf :: MasonsOf app m -> Masons app m

-- | Build a registry from bricks. Duplicate keys are not rejected here; see 'registryProblems'.
mkRegistry :: [SomeBrick] -> Registry app
mkRegistry = Registry

-- | The bricks in registration order.
registryBricks :: Registry app -> [SomeBrick]
registryBricks (Registry bricks) = bricks

-- | Index the bricks by key.
registryLookup :: Registry app -> Map BrickKey SomeBrick
registryLookup (Registry bricks) = Map.fromList (map (\entry -> (someBrickKey entry, entry)) bricks)

{- | A problem that makes a registry unfit to serve.
'RegistryDuplicateKey' means two bricks share a key; 'RegistryMissingDescription' means a brick's description is missing or blank.
-}
data RegistryProblem
  = RegistryDuplicateKey BrickKey
  | RegistryMissingDescription BrickKey
  deriving stock (Show, Eq)

-- | Report duplicate brick keys and missing or blank descriptions.
registryProblems :: Registry app -> [RegistryProblem]
registryProblems (Registry bricks) = duplicates <> missing
  where
    keys = map someBrickKey bricks
    duplicates =
      map (RegistryDuplicateKey . fst)
        . filter ((> 1) . snd)
        . Map.toList
        $ Map.fromListWith (+) (map (\key -> (key, 1 :: Int)) keys)
    missing =
      mapMaybe
        ( \(SomeBrick definition) ->
            if T.null (T.strip (brickDescription definition))
              then Just (RegistryMissingDescription (brickKey definition))
              else Nothing
        )
        bricks

-- | Render a problem as a one-line message.
describeRegistryProblem :: RegistryProblem -> Text
describeRegistryProblem = \case
  RegistryDuplicateKey key -> "brick " <> brickKeyText key <> ": duplicate brick key"
  RegistryMissingDescription key -> "brick " <> brickKeyText key <> ": missing description"

-- | The dependency slots of a brick, by slot name.
brickDependencyFields :: forall d i o. (HasDependencies d) => Brick i d o -> [(Text, Slot)]
brickDependencyFields _ = dependencyFields (Proxy @d)

-- | Render a type qualified by module, so same-named types in different modules stay distinct.
typeName :: SomeTypeRep -> Text
typeName = T.pack . renderType False

renderType :: Bool -> SomeTypeRep -> String
renderType nested representation = case splitTyConApp representation of
  (constructor, []) -> qualifiedName constructor
  (constructor, [element])
    | isListConstructor constructor -> "[" <> renderType False element <> "]"
  (constructor, arguments)
    | isTupleConstructor constructor (length arguments) ->
        "(" <> intercalate ", " (map (renderType False) arguments) <> ")"
    | otherwise ->
        parenthesize nested (unwords (qualifiedName constructor : map (renderType True) arguments))
  where
    parenthesize True text = "(" <> text <> ")"
    parenthesize False text = text

qualifiedName :: TyCon -> String
qualifiedName constructor = tyConModule constructor <> "." <> tyConName constructor

isListConstructor :: TyCon -> Bool
isListConstructor constructor = tyConName constructor `elem` ["List", "[]"]

isTupleConstructor :: TyCon -> Int -> Bool
isTupleConstructor constructor arity =
  tyConName constructor == "Tuple" <> show arity
    || tyConName constructor == "(" <> replicate (arity - 1) ',' <> ")"

-- | Render a slot's type, in brackets for a many slot.
slotTypeName :: Slot -> Text
slotTypeName Slot {slotArity, slotRep} = case slotArity of
  SlotOne -> typeName slotRep
  SlotMany -> "[" <> typeName slotRep <> "]"

-- | Turn an example input object into a map from each field to its JSON type and example value.
inputSkeleton :: Value -> Value
inputSkeleton example =
  mapToValue
    . Map.map (\value -> object ["type" .= jsonKind value, "example" .= value])
    $ valueToMap example

-- | One unique key of a brick: the dependency slots and input values that together identify an instance.
data CatalogUnique = CatalogUnique
  { catalogUniqueDependencies :: [Text]
  , catalogUniqueInputs :: [Value]
  }
  deriving stock (Show, Eq)

-- | The catalog description of one brick, with module-qualified dependency and output types.
data CatalogEntry = CatalogEntry
  { catalogEntryBrick :: BrickKey
  , catalogEntryDescription :: Text
  , catalogEntryInput :: Value
  , catalogEntryDependencies :: Map Text Text
  , catalogEntryUniques :: [CatalogUnique]
  , catalogEntryOutput :: Text
  }
  deriving stock (Show, Eq)

-- | A description of every brick in a registry, in key order, serialized as JSON.
newtype Catalog = Catalog
  { catalogBricks :: [CatalogEntry]
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "catalogUnique" ''CatalogUnique)

$(deriveJsonWith "catalogEntry" ''CatalogEntry)

$(deriveJsonWith "catalog" ''Catalog)

-- | Describe the bricks of a registry in key order.
catalogOf :: Registry app -> Catalog
catalogOf registry = Catalog {catalogBricks = map entry (Map.elems (registryLookup registry))}
  where
    entry :: SomeBrick -> CatalogEntry
    entry some@(SomeBrick definition) =
      CatalogEntry
        { catalogEntryBrick = brickKey definition
        , catalogEntryDescription = brickDescription definition
        , catalogEntryInput = maybe (object []) (inputSkeleton . toJSON) (brickExample definition)
        , catalogEntryDependencies =
            Map.fromList (map (second slotTypeName) (brickDependencyFields definition))
        , catalogEntryUniques = case brickExample definition of
            Nothing -> []
            Just sample ->
              either
                (const [])
                (map catalogUniqueOf)
                (uniquesFor definition sample (placeholderReferences (brickDependencyFields definition)))
        , catalogEntryOutput = typeName (someBrickOutputRep some)
        }

placeholderReferences :: [(Text, Slot)] -> Map Text (Bond BrickId)
placeholderReferences =
  Map.fromList
    . map
      ( \(slot, Slot {slotArity}) ->
          ( slot
          , case slotArity of
              SlotOne -> Single (BrickId slot)
              SlotMany -> Course [BrickId slot]
          )
      )

catalogUniqueOf :: UniqueKey -> CatalogUnique
catalogUniqueOf (UniqueKey parts) =
  CatalogUnique
    { catalogUniqueDependencies = mapMaybe dependencySlot (NE.toList parts)
    , catalogUniqueInputs = mapMaybe inputValue (NE.toList parts)
    }
  where
    dependencySlot (UniqueDependency (BrickId slot)) = Just slot
    dependencySlot _ = Nothing
    inputValue (UniqueInput text) = Just (decodedInput text)
    inputValue _ = Nothing
    decodedInput text = fromMaybe (String text) (decodeStrict (TE.encodeUtf8 text))
