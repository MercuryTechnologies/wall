module Wall.Brick (
  Brick (..),
  BrickKey (..),
  UniqueKey (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Wall.Validation (Validation)

newtype BrickKey = BrickKey {brickKeyText :: Text}
  deriving stock (Show, Eq, Ord)
  deriving newtype (ToJSON, FromJSON)

newtype UniqueKey = UniqueKey {uniqueKeyText :: Text}
  deriving stock (Show, Eq, Ord)

data Brick i d e c o = Brick
  { brickKey :: BrickKey
  , brickDescription :: Text
  , brickInputValidation :: i -> Validation (NonEmpty e) ()
  , brickRuntimeValidation :: i -> d -> Validation (NonEmpty e) ()
  , brickUniqueBy :: i -> Maybe UniqueKey
  , brickBuild :: forall m. (Monad m) => c m -> i -> d -> m (Either e o)
  }
