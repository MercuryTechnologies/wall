module Wall.Blueprint (
  Blueprint (..),
  Laid (..),
) where

import Data.Aeson (Value)
import Data.Map.Strict (Map)
import Data.Text (Text)

import Wall.Brick (BrickKey)
import Wall.Dependencies (Bond)
import Wall.Json (deriveJsonWith)

data Blueprint = Blueprint
  { blueprintName :: Text
  , blueprintLaid :: [Laid]
  }
  deriving stock (Show, Eq)

data Laid = Laid
  { laidId :: Text
  , laidBrick :: BrickKey
  , laidInputs :: Value
  , laidDependencies :: Map Text (Bond Text)
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "laid" ''Laid)

$(deriveJsonWith "blueprint" ''Blueprint)
