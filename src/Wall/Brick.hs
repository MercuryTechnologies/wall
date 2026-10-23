-- | Brick definitions: metadata, input validation and unique keys, with no implementation.
module Wall.Brick (
  Brick (brickKey, brickDescription, brickInputValidation, brickUniqueBy, brickExample),
  BrickKey (..),
  UniqueKey (..),
  UniquePart (..),
  brick,
  description,
  validateInput,
  uniqueBy,
  exampleInput,
  onInput,
  onDependency,
  uniquesFor,
  uniquePartsText,
) where

import Data.Aeson (FromJSON, ToJSON, encode)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Proxy (Proxy (..))
import Data.String (IsString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE

import Wall.Dependencies (Bond, BrickId (..), BrickReference (..), DependencyError, HasDependencies (..), Unscoped)
import Wall.Validation (Validation, valid)

-- | The key that identifies a brick in a registry.
newtype BrickKey = BrickKey {brickKeyText :: Text}
  deriving stock (Show, Eq, Ord)
  deriving newtype (ToJSON, FromJSON, IsString)

-- | One component of a composite unique key.
data UniquePart
  = -- | The JSON encoding of an input value.
    UniqueInput Text
  | -- | A dependency, compared by the id it refers to.
    UniqueDependency BrickId
  deriving stock (Show, Eq, Ord)

-- | A unique key made of one or more parts; @\<\>@ joins parts into a composite key.
newtype UniqueKey = UniqueKey {uniqueKeyParts :: NonEmpty UniquePart}
  deriving stock (Show, Eq, Ord)
  deriving newtype (Semigroup)

-- | Makes a key part from an input value.
onInput :: (ToJSON a) => a -> UniqueKey
onInput value = UniqueKey (UniqueInput (TL.toStrict (TLE.decodeUtf8 (encode value))) :| [])

-- | Makes a key part from a dependency reference.
onDependency :: BrickReference s a -> UniqueKey
onDependency (BrickReference brickId) = UniqueKey (UniqueDependency brickId :| [])

-- | Renders a key as a bracketed, comma-separated list of its parts.
uniquePartsText :: UniqueKey -> Text
uniquePartsText (UniqueKey parts) =
  "[" <> T.intercalate ", " (map render (NE.toList parts)) <> "]"
  where
    render = \case
      UniqueInput text -> text
      UniqueDependency (BrickId brickId) -> brickId

{- | A brick with input type @i@, dependencies type @d@ and output type @o@.
It holds metadata only; the implementation is a mason.
-}
data Brick i d o = Brick
  { brickKey :: BrickKey
  , brickDescription :: Text
  -- ^ Required; a registry with an empty or blank description is rejected.
  , brickInputValidation :: i -> Validation (NonEmpty Text) ()
  , brickUniqueBy :: i -> References d Unscoped -> [UniqueKey]
  , brickExample :: Maybe i
  -- ^ Documentation for the catalog, not a default.
  }

-- | Makes a brick with the given key; set a 'description' before registering it.
brick :: BrickKey -> Brick i d o
brick key =
  Brick
    { brickKey = key
    , brickDescription = ""
    , brickInputValidation = const valid
    , brickUniqueBy = \_ _ -> []
    , brickExample = Nothing
    }

-- | Sets the description shown in the catalog.
description :: Text -> Brick i d o -> Brick i d o
description text Brick {brickKey, brickInputValidation, brickUniqueBy, brickExample} =
  Brick {brickKey, brickDescription = text, brickInputValidation, brickUniqueBy, brickExample}

-- | Sets checks that depend only on the input; run at load and again before the mason.
validateInput :: (i -> Validation (NonEmpty Text) ()) -> Brick i d o -> Brick i d o
validateInput validation Brick {brickKey, brickDescription, brickUniqueBy, brickExample} =
  Brick {brickKey, brickDescription, brickInputValidation = validation, brickUniqueBy, brickExample}

{- | Lists unique keys among entries of this brick, each list element being its own constraint.
Checked at load (dependencies compared by the id they refer to) and at run (compared by actual outputs).
-}
uniqueBy :: (i -> References d Unscoped -> [UniqueKey]) -> Brick i d o -> Brick i d o
uniqueBy unique Brick {brickKey, brickDescription, brickInputValidation, brickExample} =
  Brick {brickKey, brickDescription, brickInputValidation, brickUniqueBy = unique, brickExample}

-- | Sets an example input for the catalog.
exampleInput :: i -> Brick i d o -> Brick i d o
exampleInput input Brick {brickKey, brickDescription, brickInputValidation, brickUniqueBy} =
  Brick {brickKey, brickDescription, brickInputValidation, brickUniqueBy, brickExample = Just input}

-- | Evaluates the brick's unique keys for an input and dependency ids, as stored in a plan.
uniquesFor ::
  forall i d o.
  (HasDependencies d) =>
  Brick i d o ->
  i ->
  Map Text (Bond BrickId) ->
  Either DependencyError [UniqueKey]
uniquesFor definition input references =
  brickUniqueBy definition input <$> dependencyReferences (Proxy @d) references
