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

import Wall.Blueprint (Blueprint (..), Laid (..))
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
              ( \laid ->
                  ( laidId laid
                  , Map.map
                      (\value -> TemplateField (jsonKind value) (Just value))
                      (valueToMap (laidInputs laid))
                  )
              )
              (blueprintLaid blueprint)
          )
    }

templateShape :: Template -> Map Text (Map Text Text)
templateShape template = Map.map (Map.map templateFieldType) (templateFields template)

spliceFill :: Blueprint -> Value -> Either Text Blueprint
spliceFill blueprint filled = do
  fills <- asObject "fill file" filled
  let laidIds = map laidId (blueprintLaid blueprint)
  for_ (Map.keys fills) $ \identifier ->
    unless (identifier `elem` laidIds) $
      Left ("unknown brick id in fill: " <> identifier)
  splicedLaid <- mapM (spliceLaid fills) (blueprintLaid blueprint)
  pure blueprint {blueprintLaid = splicedLaid}
  where
    spliceLaid fills laid = case Map.lookup (laidId laid) fills of
      Nothing -> Right laid
      Just fillValue -> do
        fieldMap <- asObject ("brick " <> laidId laid) fillValue
        let current = valueToMap (laidInputs laid)
        for_ (Map.keys fieldMap) $ \fieldKey ->
          unless (Map.member fieldKey current) $
            Left ("brick " <> laidId laid <> ": unknown field " <> fieldKey)
        pure laid {laidInputs = mapToValue (fieldMap `Map.union` current)}

asObject :: Text -> Value -> Either Text (Map Text Value)
asObject what value@(Object _) = Right (valueToMap value)
asObject what _ = Left (what <> " must be a JSON object")
