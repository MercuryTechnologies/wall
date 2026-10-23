-- | Input templates for plans and applying fill files to them.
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

import Wall.Json (deriveJsonWith, jsonKind, mapToValue, valueToMap)
import Wall.Plan (Laid (..), Plan (..))

-- | The JSON type of one input field and, if known, its current value.
data TemplateField = TemplateField
  { templateFieldType :: Text
  , templateFieldExample :: Maybe Value
  }
  deriving stock (Show, Eq)

-- | A plan's name and, per brick id, its input fields.
data Template = Template
  { templateName :: Text
  , templateFields :: Map Text (Map Text TemplateField)
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "templateField" ''TemplateField)

$(deriveJsonWith "template" ''Template)

-- | Build the input template of a plan from the current inputs of each brick.
templateOf :: Plan -> Template
templateOf plan =
  Template
    { templateName = planName plan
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
              (planLaid plan)
          )
    }

-- | Reduce a template to the JSON type of each field, per brick id.
templateShape :: Template -> Map Text (Map Text Text)
templateShape template = Map.map (Map.map templateFieldType) (templateFields template)

{- | Apply a fill file, a JSON object keyed by brick id, to a plan's inputs.
Unknown brick ids and unknown fields are rejected.
-}
spliceFill :: Plan -> Value -> Either Text Plan
spliceFill plan filled = do
  fills <- asObject "fill file" filled
  let laidIds = map laidId (planLaid plan)
  for_ (Map.keys fills) $ \identifier ->
    unless (identifier `elem` laidIds) $
      Left ("unknown brick id in fill: " <> identifier)
  splicedLaid <- mapM (spliceLaid fills) (planLaid plan)
  pure plan {planLaid = splicedLaid}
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
