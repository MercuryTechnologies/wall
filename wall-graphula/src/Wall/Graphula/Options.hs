-- | Options that adjust or filter a generated input.
module Wall.Graphula.Options (
  NodeOptions,
  edit,
  constrain,
  applyOptions,
) where

import Control.Monad ((<=<))

-- | Input adjustments; combined with '<>' they apply right to left, and 'mempty' keeps the input random.
newtype NodeOptions i = NodeOptions (i -> Maybe i)

instance Semigroup (NodeOptions i) where
  NodeOptions left <> NodeOptions right = NodeOptions (left <=< right)

instance Monoid (NodeOptions i) where
  mempty = NodeOptions Just

-- | Modify the generated input.
edit :: (i -> i) -> NodeOptions i
edit change = NodeOptions (Just . change)

-- | Reject inputs failing the predicate, so a fresh one is generated.
constrain :: (i -> Bool) -> NodeOptions i
constrain predicate = NodeOptions (\input -> if predicate input then Just input else Nothing)

-- | Apply the options; 'Nothing' means a constraint rejected the input.
applyOptions :: NodeOptions i -> i -> Maybe i
applyOptions (NodeOptions options) = options
