module Wall (
  module Wall.Layout,
  module Wall.Brick,
  module Wall.Cli,
  BrickId (..),
  BrickReference (..),
  Mortar (..),
  Bond,
  bondTargets,
  Slot (..),
  SlotArity (..),
  Dependencies,
  mkDependenciesUnchecked,
  bondMany,
  bondOne,
  mortarOf,
  mortarTargets,
  someRep,
  mkText,
  HasDependencies (..),
  DependencyError (..),
  fieldAt,
  fieldsAt,
  referenceAt,
  referencesAt,
  Proxy (..),
  module Wall.Json,
  module Wall.Load,
  module Wall.Mermaid,
  module Wall.Registry,
  module Wall.Runner,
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
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T

import Wall.Brick
import Wall.Cli
import Wall.Dependencies
import Wall.Json
import Wall.Layout
import Wall.Load
import Wall.Mermaid
import Wall.Registry
import Wall.Runner
import Wall.Template
import Wall.Validation

class (Monad m) => MonadWall m where
  lay :: (ToJSON i, HasDependencies d) => Brick i d e c o -> i -> PositionalReference d -> m (BrickReference o)
  ensure :: (ToJSON i, HasDependencies d) => Brick i d e c o -> i -> PositionalReference d -> m (BrickReference o)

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
  lay brick input dependencies = Wall (lay brick input dependencies)
  ensure brick input dependencies = Wall (ensure brick input dependencies)

data GraphState = GraphState
  { graphNext :: !Int
  , graphLaid :: [Laid]
  , graphUniques :: Map (BrickKey, UniqueKey) (BrickId, Value)
  }

newtype GraphM a = GraphM {runGraphM :: State GraphState a}
  deriving newtype (Functor, Applicative, Monad)

instance MonadWall GraphM where
  lay brick input dependencies = GraphM $ do
    state <- get
    let freshId = BrickId ("b" <> T.pack (show (graphNext state)))
        laid =
          Laid
            { laidId = brickIdText freshId
            , laidBrick = brickKey brick
            , laidInputs = toJSON input
            , laidDependencies = mortarTargets (dependenciesFor brick dependencies)
            }
    put state {graphNext = graphNext state + 1, graphLaid = laid : graphLaid state}
    pure (BrickReference freshId)
  ensure brick input dependencies = case brickUniqueBy brick input dependencies of
    [] -> lay brick input dependencies
    uniqueKeys -> GraphM $ do
      let scoped = map (\uniqueKey -> (brickKey brick, uniqueKey)) uniqueKeys
          encoded = toJSON input
      known <- gets graphUniques
      let found = map (`Map.lookup` known) scoped
      case catMaybes found of
        [] -> do
          BrickReference freshId <- runGraphM (lay brick input dependencies)
          modify' $ \state ->
            state
              { graphUniques =
                  foldr (\unique -> Map.insert unique (freshId, encoded)) (graphUniques state) scoped
              }
          pure (BrickReference freshId)
        matches@((existingId, _) : _)
          | length matches == length found
          , all (\(matchedId, storedInputs) -> matchedId == existingId && storedInputs == encoded) matches ->
              pure (BrickReference existingId)
        _ ->
          error
            ( "brick \""
                <> T.unpack (brickKeyText (brickKey brick))
                <> "\" ensured twice with conflicting unique keys "
                <> T.unpack (T.intercalate ", " (map uniquePartsText uniqueKeys))
            )

dependenciesFor :: (HasDependencies d) => Brick i d e c o -> PositionalReference d -> Dependencies d
dependenciesFor _ = positionalDependencies

graphOf :: Text -> Wall a -> Layout
graphOf name wall =
  let finalState = execState (runGraphM (wallTo wall)) (GraphState 0 [] Map.empty)
   in Layout
        { layoutName = name
        , layoutLaid = reverse (graphLaid finalState)
        }
