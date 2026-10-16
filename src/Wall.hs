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

import Control.Monad.Trans.State.Strict (State, execState, get, put)
import Data.Aeson (ToJSON (..))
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

data GraphState = GraphState
  { graphNext :: !Int
  , graphLaid :: [Laid]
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

dependenciesFor :: (HasDependencies d) => Brick i d e c o -> PositionalReference d -> Dependencies d
dependenciesFor _ = positionalDependencies

graphOf :: Text -> Wall a -> Layout
graphOf name wall =
  let finalState = execState (runGraphM (wallTo wall)) (GraphState 0 [])
   in Layout
        { layoutName = name
        , layoutLaid = reverse (graphLaid finalState)
        }
