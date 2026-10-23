-- | SQLite backing for graphula runs.
module Wall.Graphula.Sqlite (
  sqliteEntityCapabilities,
  withSqliteCapabilities,
  withSqliteBackend,
  withSqliteBackendAt,
  withSqliteCapabilitiesAt,
  selectRows,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Trans.Reader (ReaderT)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist (Entity, Key, PersistEntity, PersistEntityBackend, checkUnique, get, insertKey, insertUnique, selectList, toPersistFields)
import Database.Persist.Sql (Migration, SqlBackend, runMigrationQuiet, runSqlConn)
import Database.Persist.Sqlite (withSqliteConn)
import UnliftIO.Exception (tryAny)
import Wall.Graphula.Entity (EntityCapabilities (..), SqlEntity)

-- | Capabilities for a 'SqlBackend'; unique violations and exceptions come back as 'Left'. A keyed insert of an identical existing row succeeds.
sqliteEntityCapabilities :: SqlBackend -> EntityCapabilities IO
sqliteEntityCapabilities backend =
  EntityCapabilities
    { insertEntity = \record ->
        attempt
          backend
          ( maybe (Left "unique constraint violated") Right
              <$> insertUnique record
          )
    , insertKeyedEntity = \key record -> attempt backend (insertKeyed key record)
    }

insertKeyed ::
  (SqlEntity a) =>
  Key a ->
  a ->
  ReaderT SqlBackend IO (Either Text (Key a))
insertKeyed key record =
  get key >>= \case
    Just existing
      | toPersistFields existing == toPersistFields record -> pure (Right key)
      | otherwise -> pure (Left "key already exists")
    Nothing ->
      checkUnique record >>= \case
        Just _ -> pure (Left "unique constraint violated")
        Nothing -> do
          insertKey key record
          pure (Right key)

attempt :: SqlBackend -> ReaderT SqlBackend IO (Either Text a) -> IO (Either Text a)
attempt backend action =
  tryAny (runSqlConn action backend) >>= \case
    Left exception -> pure (Left (T.pack (show exception)))
    Right result -> pure result

-- | Open the SQLite database at the path, run the migration, then the action.
withSqliteBackendAt :: Text -> Migration -> (SqlBackend -> IO a) -> IO a
withSqliteBackendAt path migration action =
  runNoLoggingT . withSqliteConn path $ \backend -> liftIO $ do
    _ <- runSqlConn (runMigrationQuiet migration) backend
    action backend

-- | Like 'withSqliteBackendAt' on a fresh in-memory database.
withSqliteBackend :: Migration -> (SqlBackend -> IO a) -> IO a
withSqliteBackend = withSqliteBackendAt ":memory:"

-- | Like 'withSqliteBackendAt', also passing the backend's capabilities.
withSqliteCapabilitiesAt :: Text -> Migration -> (SqlBackend -> EntityCapabilities IO -> IO a) -> IO a
withSqliteCapabilitiesAt path migration action =
  withSqliteBackendAt path migration $ \backend -> action backend (sqliteEntityCapabilities backend)

-- | Like 'withSqliteCapabilitiesAt' on a fresh in-memory database.
withSqliteCapabilities :: Migration -> (SqlBackend -> EntityCapabilities IO -> IO a) -> IO a
withSqliteCapabilities = withSqliteCapabilitiesAt ":memory:"

-- | Select every row of a table.
selectRows :: (PersistEntity a, PersistEntityBackend a ~ SqlBackend) => SqlBackend -> IO [Entity a]
selectRows = runSqlConn (selectList [] [])
