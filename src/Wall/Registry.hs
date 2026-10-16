module Wall.Registry (
  Capability,
  SomeBrick (..),
  BrickRegistry (..),
  emptyBricks,
  registerBrick,
  brickDependencyFields,
  Catalog (..),
  CatalogEntry (..),
  CatalogUnique (..),
  catalogOf,
  typeName,
  slotTypeName,
  inputSkeleton,
) where

import Data.Aeson (FromJSON (..), Result (..), ToJSON (..), Value (..), decodeStrict, fromJSON, object, (.=))
import Data.Bifunctor (second)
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

type Capability env c = forall m. (Monad m) => env m -> c m

data SomeBrick env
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
      (Capability env c)

newtype BrickRegistry env = BrickRegistry
  { registryBricks :: Map BrickKey (SomeBrick env)
  }

emptyBricks :: BrickRegistry env
emptyBricks = BrickRegistry Map.empty

registerBrick ::
  forall i d e c o env.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , ToJSON o
  , ToJSON e
  , HasDependencies d
  ) =>
  Brick i d e c o -> Capability env c -> i -> BrickRegistry env -> BrickRegistry env
registerBrick brick capability example registry = case Map.lookup brickIdentifier (registryBricks registry) of
  Just _ ->
    error
      ("registerBrick: duplicate brick key " <> T.unpack (brickKeyText brickIdentifier))
  Nothing ->
    BrickRegistry
      { registryBricks =
          Map.insert
            brickIdentifier
            (SomeBrick brick (toJSON example) (SomeTypeRep (typeRep :: TypeRep o)) capability)
            (registryBricks registry)
      }
  where
    brickIdentifier = brickKey brick

brickDependencyFields :: forall d i e c o. (HasDependencies d) => Brick i d e c o -> [(Text, Slot)]
brickDependencyFields _ = dependencyFields (Proxy @d)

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

slotTypeName :: Slot -> Text
slotTypeName Slot {slotArity, slotRep} = case slotArity of
  SlotOne -> typeName slotRep
  SlotMany -> "[" <> typeName slotRep <> "]"

inputSkeleton :: Value -> Value
inputSkeleton example =
  mapToValue
    . Map.map (\value -> object ["type" .= jsonKind value, "example" .= value])
    $ valueToMap example

data CatalogUnique = CatalogUnique
  { catalogUniqueDependencies :: [Text]
  , catalogUniqueInputs :: [Value]
  }
  deriving stock (Show, Eq)

data CatalogEntry = CatalogEntry
  { catalogEntryBrick :: BrickKey
  , catalogEntryDescription :: Text
  , catalogEntryInput :: Value
  , catalogEntryDependencies :: Map Text Text
  , catalogEntryUniques :: [CatalogUnique]
  , catalogEntryOutput :: Text
  }
  deriving stock (Show, Eq)

newtype Catalog = Catalog
  { catalogBricks :: [CatalogEntry]
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "catalogUnique" ''CatalogUnique)

$(deriveJsonWith "catalogEntry" ''CatalogEntry)

$(deriveJsonWith "catalog" ''Catalog)

catalogOf :: BrickRegistry env -> Catalog
catalogOf registry = Catalog {catalogBricks = map entry (Map.toList (registryBricks registry))}
  where
    entry :: (BrickKey, SomeBrick env) -> CatalogEntry
    entry (_, SomeBrick brick example outputRepresentation _capability) =
      CatalogEntry
        { catalogEntryBrick = brickKey brick
        , catalogEntryDescription = brickDescription brick
        , catalogEntryInput = inputSkeleton example
        , catalogEntryDependencies =
            Map.fromList (map (second slotTypeName) (brickDependencyFields brick))
        , catalogEntryUniques = case fromJSON example of
            Error _ -> []
            Success exampleInput ->
              either
                (const [])
                (map catalogUniqueOf)
                (uniquesFor brick exampleInput (placeholderReferences (brickDependencyFields brick)))
        , catalogEntryOutput = typeName outputRepresentation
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
