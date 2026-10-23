-- | Plain, JSON-serializable plans: named, ordered bricks with their inputs and dependencies.
module Wall.Plan (
  Plan (..),
  Laid (..),
  planFormatVersion,
) where

import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Map.Strict (Map)
import Data.Text (Text)

import Wall.Brick (BrickKey)
import Wall.Dependencies (Bond)
import Wall.Json (deriveJsonWith)

{- | A named list of laid bricks.
Entries must appear after their dependencies; loading checks this and does not sort.
JSON: @{"formatVersion":1,"name":..,"laid":[..]}@, where @formatVersion@ defaults to 1 (anything else is rejected).
-}
data Plan = Plan
  { planName :: Text
  , planLaid :: [Laid]
  }
  deriving stock (Show, Eq)

-- | One brick placed in a plan.
data Laid = Laid
  { laidId :: Text
  , laidBrick :: BrickKey
  , laidInputs :: Value
  , laidDependencies :: Map Text (Bond Text)
  -- ^ Dependency slot name to the brick id or ids that fill it.
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "laid" ''Laid)

-- | The only plan JSON format version accepted.
planFormatVersion :: Int
planFormatVersion = 1

instance ToJSON Plan where
  toJSON Plan {planName, planLaid} =
    object
      [ "formatVersion" .= planFormatVersion
      , "name" .= planName
      , "laid" .= planLaid
      ]

instance FromJSON Plan where
  parseJSON = withObject "Plan" $ \o -> do
    version <- o .:? "formatVersion" .!= planFormatVersion
    unless (version == planFormatVersion) $
      fail ("unsupported formatVersion " <> show version <> " (expected " <> show planFormatVersion <> ")")
    Plan
      <$> o .: "name"
      <*> o .: "laid"
