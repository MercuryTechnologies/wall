-- | Bricks and masons for inserting entities.
module Wall.Graphula.Node (
  entityName,
  nodeBrick,
  keyedNodeBrick,
  nodeMason,
  keyedNodeMason,
  layGenerated,
  layEdited,
  exampleNode,
) where

import Data.Aeson (ToJSON)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist (Key, PersistEntity, entityDef, getEntityHaskellName, unEntityNameHS)
import Database.Persist.Sql (toSqlKey)
import Test.QuickCheck (Arbitrary (..), resize)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)
import Wall
import Wall.Graphula.Entity (EntityCapabilities (..), Keyed (..), SqlEntity)

-- | The lowercase entity name, used as the brick key.
entityName :: forall a. (PersistEntity a) => Text
entityName = T.toLower (unEntityNameHS (getEntityHaskellName (entityDef (Nothing :: Maybe a))))

-- | A brick built from the function that turns an entity's dependencies and input into a row.
nodeBrick :: forall a i d. (SqlEntity a, Arbitrary i) => (d -> i -> a) -> Brick i d (Key a)
nodeBrick _build =
  brick (BrickKey (entityName @a))
    & description ("Insert a generated " <> entityName @a)
    & exampleInput (exampleAt 0)

-- | Like 'nodeBrick', inserting under an explicit key.
keyedNodeBrick :: forall a i d. (SqlEntity a, Arbitrary i) => (d -> i -> a) -> Brick (Keyed a i) d (Key a)
keyedNodeBrick _build =
  brick (BrickKey (entityName @a <> "-keyed"))
    & description ("Insert a " <> entityName @a <> " under an explicit key")
    & exampleInput (Keyed (toSqlKey 1) (exampleAt 0))

insertFailure :: Text -> Text
insertFailure = ("insert failed: " <>)

-- | A mason that builds the row and inserts it through the capabilities.
nodeMason ::
  (SqlEntity a, Monad m) =>
  EntityCapabilities m ->
  (d -> i -> a) ->
  i ->
  d ->
  m (Either Text (Key a))
nodeMason capabilities build input dependencies =
  first insertFailure <$> insertEntity capabilities (build dependencies input)

-- | Like 'nodeMason', inserting under the input's key.
keyedNodeMason ::
  (SqlEntity a, Monad m) =>
  EntityCapabilities m ->
  (d -> i -> a) ->
  Keyed a i ->
  d ->
  m (Either Text (Key a))
keyedNodeMason capabilities build Keyed {keyedKey, keyedValue} dependencies =
  first insertFailure <$> insertKeyedEntity capabilities keyedKey (build dependencies keyedValue)

exampleAt :: (Arbitrary i) => Int -> i
exampleAt seed = unGen (resize 5 arbitrary) (mkQCGen seed) 5

-- | The deterministic example input used for brick examples.
exampleNode :: (Arbitrary i) => i
exampleNode = exampleAt 0

-- | Lay a brick with an input generated deterministically from the seed.
layGenerated ::
  forall i d o s.
  (Arbitrary i, ToJSON i, HasDependencies d) =>
  Brick i d o ->
  Int ->
  References d s ->
  Wall s (BrickReference s o)
layGenerated definition seed = lay definition (exampleAt seed)

-- | Like 'layGenerated', applying a change to the input first.
layEdited ::
  forall i d o s.
  (Arbitrary i, ToJSON i, HasDependencies d) =>
  Brick i d o ->
  Int ->
  (i -> i) ->
  References d s ->
  Wall s (BrickReference s o)
layEdited definition seed edit = lay definition (edit (exampleAt seed))
