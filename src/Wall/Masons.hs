{-# LANGUAGE RoleAnnotations #-}

-- | Masons: the functions that do the work for each brick.
module Wall.Masons (
  SomeMason (..),
  Masons,
  Backend (..),
  mkMasons,
  someMason,
  masonFor,
  masonEntries,
  ioBackend,
) where

import Data.Aeson (ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Typeable (Typeable)

import Wall.Brick (BrickKey)

{- | A mason with its input, dependencies and output types hidden.
The constructor wraps a function from brick input and resolved dependencies to an output or a failure.
-}
data SomeMason m
  = forall i d o.
    (Typeable i, Typeable d, Typeable o, ToJSON o) =>
    SomeMason (i -> d -> m (Either Text o))

{- | A complete set of masons for registry tag @app@ running in monad @m@.
The nominal @app@ means masons only run plans loaded against the matching registry.
-}
newtype Masons app m = Masons (Map BrickKey (SomeMason m))

type role Masons nominal nominal

-- | Builds masons from @(brickKey, someMason)@ pairs.
mkMasons :: [(BrickKey, SomeMason m)] -> Masons app m
mkMasons = Masons . Map.fromList

-- | Wraps a mason function, hiding its types.
someMason ::
  (Typeable i, Typeable d, Typeable o, ToJSON o) =>
  (i -> d -> m (Either Text o)) ->
  SomeMason m
someMason = SomeMason

-- | All masons keyed by brick key.
masonEntries :: Masons app m -> [(BrickKey, SomeMason m)]
masonEntries (Masons masons) = Map.toList masons

-- | Looks up the mason for a brick key.
masonFor :: BrickKey -> Masons app m -> Maybe (SomeMason m)
masonFor key (Masons masons) = Map.lookup key masons

-- | Masons paired with a way to run their (hidden) monad in 'IO'.
data Backend app = forall m. (Monad m) => Backend
  { backendMasons :: Masons app m
  , backendLower :: forall a. m a -> IO a
  }

-- | A backend for masons that already run in 'IO'.
ioBackend :: Masons app IO -> Backend app
ioBackend masons = Backend masons id
