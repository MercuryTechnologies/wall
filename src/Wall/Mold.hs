module Wall.Mold (
  Mold (..),
  MoldKey (..),
  UniqueKey (..),
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Wall.Validation (Validation)

newtype MoldKey = MoldKey {moldKeyText :: Text}
  deriving stock (Show, Eq, Ord)
  deriving newtype (ToJSON, FromJSON)

newtype UniqueKey = UniqueKey {uniqueKeyText :: Text}
  deriving stock (Show, Eq, Ord)

data Mold i d e c o = Mold
  { moldKey :: MoldKey
  , moldDescription :: Text
  , moldInputValidation :: i -> Validation (NonEmpty e) ()
  , moldValidation :: i -> d -> Validation (NonEmpty e) ()
  , moldUniqueBy :: i -> Maybe UniqueKey
  , moldCreate :: forall m. (Monad m) => c m -> i -> d -> m o
  }
