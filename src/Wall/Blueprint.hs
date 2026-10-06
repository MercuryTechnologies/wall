module Wall.Blueprint (
  Blueprint (..),
  Brick (..),
) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)

import Wall.Json (deriveJsonWith)
import Wall.Mold (MoldKey)

data Blueprint = Blueprint
  { blueprintName :: Text
  , blueprintBricks :: [Brick]
  }
  deriving stock (Show, Eq)

data Brick = Brick
  { brickId :: Text
  , brickMold :: MoldKey
  , brickInputs :: Value
  , brickDependencies :: Map Text Text
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "brick" ''Brick)

$(deriveJsonWith "blueprint" ''Blueprint)
