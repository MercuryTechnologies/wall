module Wall.Graphula.Node (
  entityName,
  nodeBrick,
  keyedNodeBrick,
  layGenerated,
  layEdited,
  registerNode,
  registerKeyedNode,
  exampleNode,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Typeable)
import Database.Persist (Key, PersistEntity, entityDef, getEntityHaskellName, unEntityNameHS)
import Database.Persist.Sql (toSqlKey)
import Test.QuickCheck (Arbitrary (..), resize)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Wall
import Wall.Graphula.Entity (EntityCapabilities (..), Keyed (..), SqlEntity)

entityName :: forall a. (PersistEntity a) => Text
entityName = T.toLower (unEntityNameHS (getEntityHaskellName (entityDef (Nothing :: Maybe a))))

nodeBrick :: forall a i d. (SqlEntity a) => (d -> i -> a) -> Brick i d Text EntityCapabilities (Key a)
nodeBrick build =
  Brick
    { brickKey = BrickKey (entityName @a)
    , brickDescription = "Insert a generated " <> entityName @a
    , brickInputValidation = const valid
    , brickRuntimeValidation = \_ _ -> valid
    , brickUniqueBy = const Nothing
    , brickBuild = \capabilities input dependencies ->
        insertEntity capabilities (build dependencies input)
    }

keyedNodeBrick :: forall a i d. (SqlEntity a) => (d -> i -> a) -> Brick (Keyed a i) d Text EntityCapabilities (Key a)
keyedNodeBrick build =
  Brick
    { brickKey = BrickKey (entityName @a <> "-keyed")
    , brickDescription = "Insert a " <> entityName @a <> " under an explicit key"
    , brickInputValidation = const valid
    , brickRuntimeValidation = \_ _ -> valid
    , brickUniqueBy = const Nothing
    , brickBuild = \capabilities Keyed {keyedKey, keyedValue} dependencies ->
        insertKeyedEntity capabilities keyedKey (build dependencies keyedValue)
    }

exampleAt :: (Arbitrary i) => Int -> i
exampleAt seed = unGen (resize 5 arbitrary) (mkQCGen seed) 5

exampleNode :: (Arbitrary i) => i
exampleNode = exampleAt 0

layGenerated ::
  forall i d e c o m.
  (Arbitrary i, ToJSON i, HasDependencies d, MonadWall m) =>
  Brick i d e c o ->
  Int ->
  PositionalReference d ->
  m (BrickReference o)
layGenerated brick seed = lay brick (exampleAt seed)

layEdited ::
  forall i d e c o m.
  (Arbitrary i, ToJSON i, HasDependencies d, MonadWall m) =>
  Brick i d e c o ->
  Int ->
  (i -> i) ->
  PositionalReference d ->
  m (BrickReference o)
layEdited brick seed edit = lay brick (edit (exampleAt seed))

registerNode ::
  forall a i d.
  ( SqlEntity a
  , Arbitrary i
  , Typeable i
  , ToJSON i
  , FromJSON i
  , HasDependencies d
  ) =>
  (d -> i -> a) ->
  EntityCapabilities IO ->
  BrickRegistry ->
  BrickRegistry
registerNode build capabilities =
  registerBrick (nodeBrick build) capabilities (exampleAt @i 0)

registerKeyedNode ::
  forall a i d.
  ( SqlEntity a
  , Arbitrary i
  , Typeable i
  , ToJSON i
  , FromJSON i
  , HasDependencies d
  ) =>
  (d -> i -> a) ->
  EntityCapabilities IO ->
  BrickRegistry ->
  BrickRegistry
registerKeyedNode build capabilities =
  registerBrick (keyedNodeBrick build) capabilities (Keyed (toSqlKey 1) (exampleAt @i 0))
