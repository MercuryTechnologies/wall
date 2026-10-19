module Wall.Graphula.Support (
  runWall,
  runGenerated,
  runGeneratedOutputs,
  planOf,
  runGeneratedWith,
  replay,
  failingFirst,
) where

import Data.IORef (atomicModifyIORef', newIORef)
import Data.Text (Text)
import Database.Persist.Sql (SqlBackend)
import Wall
import Wall.Graphula

planOf :: Text -> Wall a -> Plan
planOf name wall = layoutPlan (layoutOf name (noOutput <$ wall))

runWall :: Wall a -> (SqlBackend -> RunReport -> IO b) -> IO b
runWall wall = replay (planOf "test" wall)

runGeneratedOutputsWith ::
  (GraphulaConfig -> GraphulaConfig) ->
  Int ->
  GraphulaT IO (Outputs t) ->
  (SqlBackend -> GraphulaRun t -> IO b) ->
  IO b
runGeneratedOutputsWith configure seed program continue =
  withSqliteCapabilities migrateAll $ \backend capabilities -> do
    run <- runGraphulaT (configure (graphulaConfig "generated" seed)) capabilities program
    continue backend run

runGeneratedOutputs :: Int -> GraphulaT IO (Outputs t) -> (SqlBackend -> GraphulaRun t -> IO b) -> IO b
runGeneratedOutputs = runGeneratedOutputsWith id

runGeneratedWith ::
  (GraphulaConfig -> GraphulaConfig) ->
  Int ->
  GraphulaT IO a ->
  (SqlBackend -> GraphulaRun () -> IO b) ->
  IO b
runGeneratedWith configure seed program = runGeneratedOutputsWith configure seed (noOutput <$ program)

runGenerated :: Int -> GraphulaT IO a -> (SqlBackend -> GraphulaRun () -> IO b) -> IO b
runGenerated = runGeneratedWith id

replay :: Plan -> (SqlBackend -> RunReport -> IO b) -> IO b
replay plan continue =
  withSqliteCapabilities migrateAll $ \backend capabilities -> do
    result <- runPlan entityBricks capabilities plan noOutput
    case result of
      Left (RunBricksFailed report) -> continue backend report
      Left failure -> fail (show failure)
      Right ((), report) -> continue backend report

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
