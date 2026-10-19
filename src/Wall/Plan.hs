module Wall.Plan (
  Plan (..),
  Laid (..),
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Wall.Brick (BrickKey)
import Wall.Dependencies (Bond)
import Wall.Json (deriveJsonWith)

data Plan = Plan
  { planName :: Text
  , planLaid :: [Laid]
  , planRoots :: [Text]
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

instance ToJSON Plan where
  toJSON Plan {planName, planLaid, planRoots} =
    object
      [ "name" .= planName
      , "roots" .= planRoots
      , "laid" .= planLaid
      ]

instance FromJSON Plan where
  parseJSON = withObject "Plan" $ \o ->
    Plan
      <$> o .: "name"
      <*> o .: "laid"
      <*> (o .:? "roots" .!= [])
