module Wall.Brick (
  Brick (..),
  BrickKey (..),
  UniqueKey (..),
  UniquePart (..),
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
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE

import Wall.Dependencies (Bond, BrickId (..), BrickReference (..), DependencyError, HasDependencies (..))
import Wall.Validation (Validation)

newtype BrickKey = BrickKey {brickKeyText :: Text}
  deriving stock (Show, Eq, Ord)
  deriving newtype (ToJSON, FromJSON)

data UniquePart
  = UniqueInput Text
  | UniqueDependency BrickId
  deriving stock (Show, Eq, Ord)

newtype UniqueKey = UniqueKey {uniqueKeyParts :: NonEmpty UniquePart}
  deriving stock (Show, Eq, Ord)
  deriving newtype (Semigroup)

onInput :: (ToJSON a) => a -> UniqueKey
onInput value = UniqueKey (UniqueInput (TL.toStrict (TLE.decodeUtf8 (encode value))) :| [])

onDependency :: BrickReference a -> UniqueKey
onDependency (BrickReference brickId) = UniqueKey (UniqueDependency brickId :| [])

uniquePartsText :: UniqueKey -> Text
uniquePartsText (UniqueKey parts) =
  "[" <> T.intercalate ", " (map render (NE.toList parts)) <> "]"
  where
    render = \case
      UniqueInput text -> text
      UniqueDependency (BrickId brickId) -> brickId

data Brick i d e c o = Brick
  { brickKey :: BrickKey
  , brickDescription :: Text
  , brickInputValidation :: i -> Validation (NonEmpty e) ()
  , brickRuntimeValidation :: i -> d -> Validation (NonEmpty e) ()
  , brickUniqueBy :: i -> PositionalReference d -> [UniqueKey]
  , brickBuild :: forall m. (Monad m) => c m -> i -> d -> m (Either e o)
  }

uniquesFor ::
  forall i d e c o.
  (HasDependencies d) =>
  Brick i d e c o ->
  i ->
  Map Text (Bond BrickId) ->
  Either DependencyError [UniqueKey]
uniquesFor brick input references =
  brickUniqueBy brick input <$> dependencyReferences (Proxy @d) references
