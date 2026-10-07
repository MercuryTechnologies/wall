module Wall.Graphula.Support (
  runWall,
  runGenerated,
  runGeneratedWith,
  replay,
  failingFirst,
) where

import Data.Aeson (toJSON)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Database.Persist.Sql (SqlBackend)
import Wall
import Wall.Graphula

runWall :: Wall a -> (SqlBackend -> RunReport -> IO b) -> IO b
runWall wall continue =
  withSqliteCapabilities migrateAll $ \backend capabilities -> do
    result <- runBlueprint (entityBricks capabilities) (toJSON (graphOf "test" wall))
    case result of
      Left errors -> fail (show errors)
      Right report -> continue backend report

runGeneratedWith ::
  (GraphulaConfig -> GraphulaConfig) ->
  Int ->
  GraphulaT IO a ->
  (SqlBackend -> GraphulaRun a -> IO b) ->
  IO b
runGeneratedWith configure seed program continue =
  withSqliteCapabilities migrateAll $ \backend capabilities -> do
    run <- runGraphulaT (configure (graphulaConfig "generated" seed)) capabilities program
    continue backend run

runGenerated :: Int -> GraphulaT IO a -> (SqlBackend -> GraphulaRun a -> IO b) -> IO b
runGenerated = runGeneratedWith id

replay :: Blueprint -> (SqlBackend -> RunReport -> IO b) -> IO b
replay blueprint continue =
  withSqliteCapabilities migrateAll $ \backend capabilities -> do
    result <- runBlueprint (entityBricks capabilities) (toJSON blueprint)
    case result of
      Left errors -> fail (show errors)
      Right report -> continue backend report

failingFirst :: Int -> EntityCapabilities IO -> IO (EntityCapabilities IO)
failingFirst failures capabilities = do
  remaining <- newIORef failures
  let gate :: Text -> IO a -> IO (Either Text a)
      gate message action = do
        failing <- atomicModifyIORef' remaining (\left -> (max 0 (left - 1), left > 0))
        if failing then pure (Left message) else Right <$> action
      flatten = fmap (either Left id)
  pure
    EntityCapabilities
      { insertEntity = flatten . gate "injected failure" . insertEntity capabilities
      , insertKeyedEntity = \key record -> flatten (gate "injected failure" (insertKeyedEntity capabilities key record))
      }
