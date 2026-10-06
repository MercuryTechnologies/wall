module Wall.Registry (
  SomeBrick (..),
  BrickRegistry (..),
  emptyBricks,
  registerBrick,
  brickDependencyFields,
  Catalog (..),
  CatalogEntry (..),
  catalogOf,
  typeName,
  slotTypeName,
  inputSkeleton,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, (.=))
import Data.Bifunctor (second)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep (..), TypeRep, someTypeRepTyCon, tyConName, typeRep)

import Wall.Brick (Brick (..), BrickKey (..))
import Wall.Dependencies (HasDependencies (..), Slot (..), SlotArity (..))
import Wall.Json (deriveJsonWith, jsonKind, mapToValue, valueToMap)

data SomeBrick
  = forall i d e c o.
    ( Typeable i
    , Typeable o
    , ToJSON i
    , FromJSON i
    , ToJSON o
    , ToJSON e
    , HasDependencies d
    ) =>
    SomeBrick
      (Brick i d e c o)
      Value
      SomeTypeRep
      (i -> d -> IO (Either e o))

newtype BrickRegistry = BrickRegistry
  { registryBricks :: Map BrickKey SomeBrick
  }

emptyBricks :: BrickRegistry
emptyBricks = BrickRegistry Map.empty

registerBrick ::
  forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , ToJSON o
  , ToJSON e
  , HasDependencies d
  ) =>
  Brick i d e c o -> c IO -> i -> BrickRegistry -> BrickRegistry
registerBrick brick capabilities example registry = case Map.lookup brickIdentifier (registryBricks registry) of
  Just _ ->
    error
      ("registerBrick: duplicate brick key " <> T.unpack (brickKeyText brickIdentifier))
  Nothing ->
    BrickRegistry
      { registryBricks =
          Map.insert
            brickIdentifier
            (SomeBrick brick (toJSON example) (SomeTypeRep (typeRep :: TypeRep o)) create)
            (registryBricks registry)
      }
  where
    brickIdentifier = brickKey brick
    create = brickBuild brick capabilities

brickDependencyFields :: forall d i e c o. (HasDependencies d) => Brick i d e c o -> [(Text, Slot)]
brickDependencyFields _ = dependencyFields (Proxy @d)

typeName :: SomeTypeRep -> Text
typeName typeRepresentation = T.pack (tyConName (someTypeRepTyCon typeRepresentation))

slotTypeName :: Slot -> Text
slotTypeName Slot {slotArity, slotRep} = case slotArity of
  SlotOne -> typeName slotRep
  SlotMany -> "[" <> typeName slotRep <> "]"

inputSkeleton :: Value -> Value
inputSkeleton example =
  mapToValue
    . Map.map (\value -> object ["type" .= jsonKind value, "example" .= value])
    $ valueToMap example

data CatalogEntry = CatalogEntry
  { catalogEntryBrick :: BrickKey
  , catalogEntryDescription :: Text
  , catalogEntryInput :: Value
  , catalogEntryDependencies :: Map Text Text
  , catalogEntryOutput :: Text
  }
  deriving stock (Show, Eq)

newtype Catalog = Catalog
  { catalogBricks :: [CatalogEntry]
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "catalogEntry" ''CatalogEntry)

$(deriveJsonWith "catalog" ''Catalog)

catalogOf :: BrickRegistry -> Catalog
catalogOf registry = Catalog {catalogBricks = map entry (Map.toList (registryBricks registry))}
  where
    entry :: (BrickKey, SomeBrick) -> CatalogEntry
    entry (_, SomeBrick brick example outputRep _create) =
      CatalogEntry
        { catalogEntryBrick = brickKey brick
        , catalogEntryDescription = brickDescription brick
        , catalogEntryInput = inputSkeleton example
        , catalogEntryDependencies =
            Map.fromList (map (second slotTypeName) (brickDependencyFields brick))
        , catalogEntryOutput = typeName outputRep
        }
