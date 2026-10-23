{- | wall describes how the things a system needs are created, and in what order.

A brick describes one kind of thing, a registry lists every brick of an
application, masons do the work for each brick, a plan is plain data naming
the bricks to create, and a layout is a plan built in Haskell.
-}
module Wall (
  -- * Bricks
  module Wall.Brick,
  module Wall.Validation,
  (&),

  -- * Dependencies
  BrickId (..),
  BrickReference,
  Unscoped,
  unsafeReference,
  referenceId,
  HasDependencies (..),
  DependencyError (..),
  Dependencies,
  mkDependenciesUnchecked,
  Mortar (..),
  Bond,
  bondTargets,
  bondOne,
  bondMany,
  mortarOf,
  mortarTargets,
  Slot (..),
  SlotArity (..),
  someRep,
  mkText,
  fieldAt,
  fieldsAt,
  referenceAt,
  referencesAt,
  Proxy (..),

  -- * Layouts
  Wall,
  lay,
  layoutOf,
  layoutWith,
  module Wall.Layout,

  -- * Registries and masons
  module Wall.Registry,
  module Wall.Masons,

  -- * Plans
  module Wall.Plan,
  module Wall.Json,
  module Wall.Template,
  module Wall.Mermaid,

  -- * Loading and running
  module Wall.Load,
  module Wall.Runner,

  -- * Command line
  module Wall.Cli,
) where

import Control.Monad.Trans.State.Strict (State, get, put, runState)
import Data.Aeson (ToJSON (..))
import Data.Function ((&))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Typeable)

import Wall.Brick
import Wall.Cli
import Wall.Dependencies
import Wall.Json
import Wall.Layout
import Wall.Load
import Wall.Masons
import Wall.Mermaid
import Wall.Plan
import Wall.Registry
import Wall.Runner
import Wall.Template
import Wall.Validation

data GraphState = GraphState
  { graphNext :: !Int
  , graphLaid :: [Laid]
  }

-- | Builds a layout by laying bricks in order; the scope @s@ ties references to it.
newtype Wall s a = Wall (State GraphState a)
  deriving newtype (Functor, Applicative, Monad)

-- | Makes a reference from an id without checking it; the caller vouches for the scope and type.
unsafeReference :: BrickId -> BrickReference s a
unsafeReference = BrickReference

-- | The id of the brick a reference points to.
referenceId :: BrickReference s a -> BrickId
referenceId (BrickReference identifier) = identifier

-- | Adds a brick with its input and dependency references to the layout, and returns a reference to its output.
lay ::
  forall i d o s.
  (ToJSON i, HasDependencies d) =>
  Brick i d o ->
  i ->
  References d s ->
  Wall s (BrickReference s o)
lay definition input references = Wall $ do
  state <- get
  let freshId = BrickId ("b" <> T.pack (show (graphNext state)))
      laid =
        Laid
          { laidId = brickIdText freshId
          , laidBrick = brickKey definition
          , laidInputs = toJSON input
          , laidDependencies = mortarTargets (toDependencies @d @s references)
          }
  put state {graphNext = graphNext state + 1, graphLaid = laid : graphLaid state}
  pure (BrickReference freshId)

runWall :: Wall s a -> (a, GraphState)
runWall (Wall action) = runState action (GraphState 0 [])

-- | Builds a layout named @name@ that returns the given outputs.
layoutWith :: Text -> (forall s. Wall s (Outputs s t)) -> Layout t
layoutWith name wall =
  let (outputs, finalState) = runWall wall
   in Layout
        { layoutPlan =
            Plan
              { planName = name
              , planLaid = reverse (graphLaid finalState)
              }
        , layoutOutputs = unscopeOutputs outputs
        }

-- | Builds a layout that returns the output of one reference.
layoutOf :: (Typeable o) => Text -> (forall s. Wall s (BrickReference s o)) -> Layout o
layoutOf name wall = layoutWith name (output <$> wall)
