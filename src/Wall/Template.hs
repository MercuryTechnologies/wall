module Wall.Template (
  Template (..),
  TemplateField (..),
  templateOf,
  templateShape,
  spliceFill,
) where

import Control.Monad (unless)
import Data.Aeson (Value (..))
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

import Wall.Blueprint (Blueprint (..), Brick (..))
import Wall.Json (deriveJsonWith, jsonKind, mapToValue, valueToMap)

data TemplateField = TemplateField
  { templateFieldType :: Text
  , templateFieldExample :: Maybe Value
  }
  deriving stock (Show, Eq)

data Template = Template
  { templateName :: Text
  , templateFields :: Map Text (Map Text TemplateField)
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "templateField" ''TemplateField)

$(deriveJsonWith "template" ''Template)

templateOf :: Blueprint -> Template
templateOf blueprint =
  Template
    { templateName = blueprintName blueprint
    , templateFields =
        Map.fromList
          ( map
              ( \brick ->
                  ( brickId brick
                  , Map.map
                      (\value -> TemplateField (jsonKind value) (Just value))
                      (valueToMap (brickInputs brick))
                  )
              )
              (blueprintBricks blueprint)
          )
    }

templateShape :: Template -> Map Text (Map Text Text)
templateShape template = Map.map (Map.map templateFieldType) (templateFields template)

spliceFill :: Blueprint -> Value -> Either Text Blueprint
spliceFill blueprint filled = do
  fills <- asObject "fill file" filled
  let brickIds = map brickId (blueprintBricks blueprint)
  for_ (Map.keys fills) $ \identifier ->
    unless (identifier `elem` brickIds) $
      Left ("unknown brick id in fill: " <> identifier)
  splicedBricks <- mapM (spliceBrick fills) (blueprintBricks blueprint)
  pure blueprint {blueprintBricks = splicedBricks}
  where
    spliceBrick fills brick = case Map.lookup (brickId brick) fills of
      Nothing -> Right brick
      Just fillValue -> do
        fieldMap <- asObject ("brick " <> brickId brick) fillValue
        let current = valueToMap (brickInputs brick)
        for_ (Map.keys fieldMap) $ \fieldKey ->
          unless (Map.member fieldKey current) $
            Left ("brick " <> brickId brick <> ": unknown field " <> fieldKey)
        pure brick {brickInputs = mapToValue (fieldMap `Map.union` current)}

asObject :: Text -> Value -> Either Text (Map Text Value)
asObject what value@(Object _) = Right (valueToMap value)
asObject what _ = Left (what <> " must be a JSON object")
