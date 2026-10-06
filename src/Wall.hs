module Wall (
  module Wall.Blueprint,
  module Wall.Cli,
  module Wall.Dependencies,
  module Wall.Json,
  module Wall.Load,
  module Wall.Mold,
  module Wall.Registry,
  module Wall.Template,
  module Wall.Validation,
  MonadWall (..),
  Wall,
  wallTo,
  graphOf,
) where

import Control.Monad.Trans.State.Strict (State, execState, get, gets, modify', put)
import Data.Aeson (ToJSON (..), Value)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

import Wall.Blueprint
import Wall.Cli
import Wall.Dependencies
import Wall.Json
import Wall.Load
import Wall.Mold
import Wall.Registry
import Wall.Template
import Wall.Validation

class (Monad m) => MonadWall m where
  lay :: (ToJSON i) => Mold i d e c o -> i -> Dependencies d -> m (BrickRef o)
  ensure :: (ToJSON i) => Mold i d e c o -> i -> Dependencies d -> m (BrickRef o)

newtype Wall a = Wall (forall m. (MonadWall m) => m a)

wallTo :: forall m a. (MonadWall m) => Wall a -> m a
wallTo (Wall wallAction) = wallAction

instance Functor Wall where
  fmap function (Wall wallAction) = Wall (fmap function wallAction)

instance Applicative Wall where
  pure value = Wall (pure value)
  Wall wallFunction <*> Wall wallAction = Wall (wallFunction <*> wallAction)

instance Monad Wall where
  Wall wallAction >>= next = Wall (wallAction >>= \value -> wallTo (next value))

instance MonadWall Wall where
  lay mold input dependencies = Wall (lay mold input dependencies)
  ensure mold input dependencies = Wall (ensure mold input dependencies)

data GraphState = GraphState
  { graphNext :: !Int
  , graphBricks :: [Brick]
  , graphUniques :: Map (MoldKey, UniqueKey) (BrickId, Value)
  }

newtype GraphM a = GraphM {runGraphM :: State GraphState a}
  deriving newtype (Functor, Applicative, Monad)

instance MonadWall GraphM where
  lay mold input dependencies = GraphM $ do
    state <- get
    let freshId = BrickId ("b" <> T.pack (show (graphNext state)))
        brick =
          Brick
            { brickId = brickIdText freshId
            , brickMold = moldKey mold
            , brickInputs = toJSON input
            , brickDependencies = mortarTargets dependencies
            }
    put state {graphNext = graphNext state + 1, graphBricks = brick : graphBricks state}
    pure (BrickRef freshId)
  ensure mold input dependencies = case moldUniqueBy mold input of
    Nothing -> lay mold input dependencies
    Just uniqueKey -> GraphM $ do
      let unique = (moldKey mold, uniqueKey)
      found <- gets (Map.lookup unique . graphUniques)
      case found of
        Just (existingId, storedInputs)
          | storedInputs == toJSON input -> pure (BrickRef existingId)
          | otherwise ->
              error
                ( "mold \""
                    <> T.unpack (moldKeyText (moldKey mold))
                    <> "\" ensured twice with unique key \""
                    <> T.unpack (uniqueKeyText uniqueKey)
                    <> "\" but different inputs"
                )
        Nothing -> do
          BrickRef freshId <- runGraphM (lay mold input dependencies)
          modify' $ \state ->
            state {graphUniques = Map.insert unique (freshId, toJSON input) (graphUniques state)}
          pure (BrickRef freshId)

graphOf :: Text -> Wall a -> Blueprint
graphOf name wall =
  let finalState = execState (runGraphM (wallTo wall)) (GraphState 0 [] Map.empty)
   in Blueprint
        { blueprintName = name
        , blueprintBricks = reverse (graphBricks finalState)
        }
