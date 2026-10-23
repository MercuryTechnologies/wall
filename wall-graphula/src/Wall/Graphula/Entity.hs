-- | What an entity needs to be inserted through SQL.
module Wall.Graphula.Entity (
  SqlEntity,
  EntityCapabilities (..),
  Keyed (..),
) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Typeable (Typeable)
import Database.Persist (Key, PersistEntity, PersistEntityBackend, SafeToInsert)
import Database.Persist.Sql (SqlBackend, ToBackendKey)

-- | Constraint for entities that can be inserted, keyed and serialised by graphula.
type SqlEntity a =
  ( PersistEntity a
  , PersistEntityBackend a ~ SqlBackend
  , SafeToInsert a
  , ToBackendKey SqlBackend a
  , ToJSON (Key a)
  , Typeable a
  )

-- | How to insert entities in the monad @m@.
data EntityCapabilities m = EntityCapabilities
  { insertEntity :: forall a. (SqlEntity a) => a -> m (Either Text (Key a))
  -- ^ Insert under a generated key; 'Left' carries the reason it failed.
  , insertKeyedEntity :: forall a. (SqlEntity a) => Key a -> a -> m (Either Text (Key a))
  -- ^ Insert under the given key.
  }

-- | An input paired with the explicit key its entity is inserted under.
data Keyed a i = Keyed
  { keyedKey :: Key a
  , keyedValue :: i
  }

deriving stock instance (Show (Key a), Show i) => Show (Keyed a i)

deriving stock instance (Eq (Key a), Eq i) => Eq (Keyed a i)

instance (PersistEntity a, ToJSON i) => ToJSON (Keyed a i) where
  toJSON Keyed {keyedKey, keyedValue} = object ["key" .= keyedKey, "value" .= keyedValue]

instance (PersistEntity a, FromJSON i) => FromJSON (Keyed a i) where
  parseJSON = withObject "Keyed" $ \fields ->
    Keyed <$> fields .: "key" <*> fields .: "value"
