module Wall.Registry (
  SomeMold (..),
  MoldRegistry,
  emptyMolds,
  registerMold,
  moldDependencyFields,
  Catalog (..),
  CatalogEntry (..),
  catalogOf,
  typeName,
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

import Wall.Dependencies (HasDependencies (..))
import Wall.Json (deriveJsonWith, jsonKind, mapToValue, valueToMap)
import Wall.Mold (Mold (..), MoldKey (..))

data SomeMold
  = forall i d e c o.
    ( Typeable i
    , Typeable o
    , ToJSON i
    , FromJSON i
    , HasDependencies d
    ) =>
    SomeMold
      (Mold i d e c o)
      Value
      SomeTypeRep

type MoldRegistry = Map MoldKey SomeMold

emptyMolds :: MoldRegistry
emptyMolds = Map.empty

registerMold ::
  forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , HasDependencies d
  ) =>
  Mold i d e c o -> i -> MoldRegistry -> MoldRegistry
registerMold mold example registry = case Map.lookup moldIdentifier registry of
  Just _ ->
    error
      ("registerMold: duplicate mold key " <> T.unpack (moldKeyText moldIdentifier))
  Nothing ->
    Map.insert
      moldIdentifier
      (SomeMold mold (toJSON example) (SomeTypeRep (typeRep :: TypeRep o)))
      registry
  where
    moldIdentifier = moldKey mold

moldDependencyFields :: forall d i e c o. (HasDependencies d) => Mold i d e c o -> [(Text, SomeTypeRep)]
moldDependencyFields _ = dependencyFields (Proxy @d)

typeName :: SomeTypeRep -> Text
typeName typeRepresentation = T.pack (tyConName (someTypeRepTyCon typeRepresentation))

inputSkeleton :: Value -> Value
inputSkeleton example =
  mapToValue
    . Map.map (\value -> object ["type" .= jsonKind value, "example" .= value])
    $ valueToMap example

data CatalogEntry = CatalogEntry
  { catalogEntryMold :: MoldKey
  , catalogEntryDescription :: Text
  , catalogEntryInput :: Value
  , catalogEntryDependencies :: Map Text Text
  , catalogEntryOutput :: Text
  }
  deriving stock (Show, Eq)

newtype Catalog = Catalog
  { catalogMolds :: [CatalogEntry]
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "catalogEntry" ''CatalogEntry)

$(deriveJsonWith "catalog" ''Catalog)

catalogOf :: MoldRegistry -> Catalog
catalogOf registry = Catalog {catalogMolds = map entry (Map.toList registry)}
  where
    entry :: (MoldKey, SomeMold) -> CatalogEntry
    entry (_, SomeMold mold example outputRep) =
      CatalogEntry
        { catalogEntryMold = moldKey mold
        , catalogEntryDescription = moldDescription mold
        , catalogEntryInput = inputSkeleton example
        , catalogEntryDependencies =
            Map.fromList (map (second typeName) (moldDependencyFields mold))
        , catalogEntryOutput = typeName outputRep
        }
