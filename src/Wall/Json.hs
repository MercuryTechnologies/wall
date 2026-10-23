-- | JSON helpers shared by the library.
module Wall.Json (
  deriveJsonWith,
  jsonKind,
  mapToValue,
  valueToMap,
  lowerFirst,
) where

import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.TH (Options (..), defaultOptions, deriveJSON)
import Data.Bifunctor (first)
import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Language.Haskell.TH

-- | The JSON type name of a value: @string@, @number@, @boolean@, @null@, @array@ or @object@.
jsonKind :: Value -> Text
jsonKind = \case
  String _ -> "string"
  Number _ -> "number"
  Bool _ -> "boolean"
  Null -> "null"
  Array _ -> "array"
  Object _ -> "object"

-- | The fields of a JSON object; any other value gives an empty map.
valueToMap :: Value -> Map Text Value
valueToMap (Object keyValuePairs) =
  Map.fromList (map (first Key.toText) (KeyMap.toList keyValuePairs))
valueToMap _ = Map.empty

-- | Build a JSON object from a map.
mapToValue :: Map Text Value -> Value
mapToValue = Object . KeyMap.fromList . map (first Key.fromText) . Map.toList

-- | Lowercase the first character.
lowerFirst :: String -> String
lowerFirst (character : rest) = toLower character : rest
lowerFirst [] = []

{- | Derive JSON instances for a single-constructor record, stripping a field prefix and lowercasing the next letter for the key.
Nothing fields are omitted. Fails if a field lacks the prefix or two fields collide on a key.
-}
deriveJsonWith :: String -> Name -> Q [Dec]
deriveJsonWith prefix name = do
  fieldNames <- recordFieldNames name
  keys <- traverse (stripKey prefix name) fieldNames
  checkDuplicateKeys name keys
  deriveJSON jsonOptions name
  where
    jsonOptions =
      defaultOptions
        { fieldLabelModifier = lowerFirst . drop (length prefix)
        , omitNothingFields = True
        }

stripKey :: String -> Name -> Name -> Q String
stripKey prefix typeName fieldName
  | prefix `isPrefixOf` base && length base > length prefix =
      pure (lowerFirst (drop (length prefix) base))
  | otherwise =
      fail
        ( "deriveJsonWith: field "
            <> base
            <> " of "
            <> nameBase typeName
            <> " does not start with prefix \""
            <> prefix
            <> "\""
        )
  where
    base = nameBase fieldName

recordFieldNames :: Name -> Q [Name]
recordFieldNames name = do
  info <- reify name
  case info of
    TyConI (DataD _ _ _ _ [RecC _ fields] _) -> pure (map fieldNameOf fields)
    TyConI (NewtypeD _ _ _ _ (RecC _ fields) _) -> pure (map fieldNameOf fields)
    _ -> fail ("deriveJsonWith: " <> nameBase name <> ": expected a single-constructor record")
  where
    fieldNameOf (fieldName, _strictness, _fieldType) = fieldName

checkDuplicateKeys :: Name -> [String] -> Q ()
checkDuplicateKeys typeName keys = case duplicates keys of
  (duplicate : _) ->
    fail ("deriveJsonWith: " <> nameBase typeName <> ": fields collide on key \"" <> duplicate <> "\"")
  [] -> pure ()

duplicates :: (Eq a) => [a] -> [a]
duplicates = go []
  where
    go _ [] = []
    go seen (item : items)
      | item `elem` seen = item : go seen items
      | otherwise = go (item : seen) items
