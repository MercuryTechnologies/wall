module Wall.Graphula.Options (
  NodeOptions,
  edit,
  constrain,
  applyOptions,
) where

import Control.Monad ((<=<))

newtype NodeOptions i = NodeOptions (i -> Maybe i)

instance Semigroup (NodeOptions i) where
  NodeOptions left <> NodeOptions right = NodeOptions (left <=< right)

instance Monoid (NodeOptions i) where
  mempty = NodeOptions Just

edit :: (i -> i) -> NodeOptions i
edit change = NodeOptions (Just . change)

constrain :: (i -> Bool) -> NodeOptions i
constrain predicate = NodeOptions (\input -> if predicate input then Just input else Nothing)

applyOptions :: NodeOptions i -> i -> Maybe i
applyOptions (NodeOptions options) = options
