module Wall.Graphula.Support (runWall) where

import Data.Aeson (toJSON)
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
