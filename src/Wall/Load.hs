module Wall.Load (
  LoadedBrick (..),
  loadBlueprint,
) where

import Data.Aeson (FromJSON (..), Result (..), ToJSON (..), Value, fromJSON)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep)

import Wall.Blueprint (Blueprint (..), Brick (..))
import Wall.Dependencies (BrickId (..), HasDependencies)
import Wall.Mold (Mold, MoldKey (..))
import Wall.Registry (MoldRegistry, SomeMold (..), moldDependencyFields, typeName)
import Wall.Validation (Validation, failure, getValidation, valid, validates)

data LoadedBrick
  = forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , HasDependencies d
  ) =>
  LoadedBrick
  { loadedBrickId :: Text
  , loadedBrickMold :: Mold i d e c o
  , loadedBrickInput :: i
  , loadedBrickDependencies :: Map Text BrickId
  }

loadBlueprint :: MoldRegistry -> Value -> Either (NonEmpty Text) [LoadedBrick]
loadBlueprint registry value = case fromJSON value of
  Error err -> Left ("invalid blueprint: " <> T.pack err :| [])
  Success blueprint -> getValidation (validateBlueprint registry blueprint)

validateBlueprint :: MoldRegistry -> Blueprint -> Validation (NonEmpty Text) [LoadedBrick]
validateBlueprint registry blueprint =
  traverse
    (checkBrick registry outputReps positions)
    (zip [0 :: Int ..] (blueprintBricks blueprint))
  where
    outputReps =
      Map.fromList
        ( mapMaybe
            ( \brick -> case Map.lookup (brickMold brick) registry of
                Just (SomeMold _ _ outputRep) -> Just (brickId brick, outputRep)
                Nothing -> Nothing
            )
            (blueprintBricks blueprint)
        )
    positions =
      Map.fromList (zip (map brickId (blueprintBricks blueprint)) [0 :: Int ..])

checkBrick ::
  MoldRegistry ->
  Map Text SomeTypeRep ->
  Map Text Int ->
  (Int, Brick) ->
  Validation (NonEmpty Text) LoadedBrick
checkBrick registry outputReps positions (index, brick) =
  case Map.lookup (brickMold brick) registry of
    Nothing ->
      failure
        ("brick " <> brickId brick <> ": unknown mold " <> moldKeyText (brickMold brick))
    Just (SomeMold mold _example _outputRep) ->
      let input = validates $ case fromJSON (brickInputs brick) of
            Error err ->
              Left ("brick " <> brickId brick <> ": invalid inputs: " <> T.pack err)
            Success parsedInput -> Right parsedInput
          expected = Map.fromList (moldDependencyFields mold)
          provided = brickDependencies brick
          missing =
            filter (\slot -> not (Map.member slot provided)) (Map.keys expected)
          missingErrs =
            for_ missing $ \slot ->
              failure (brickId brick <> " dependencies." <> slot <> ": missing")
          wired =
            Map.traverseWithKey
              (checkEdge index (brickId brick) expected outputReps positions)
              provided
       in ( \parsedInput () wiring ->
              LoadedBrick
                { loadedBrickId = brickId brick
                , loadedBrickMold = mold
                , loadedBrickInput = parsedInput
                , loadedBrickDependencies = wiring
                }
          )
            <$> input
            <*> missingErrs
            <*> wired
  where
    checkEdge index brickIdentifier expected outputReps positions slot target =
      BrickId target <$ (checkSlot *> checkOrder *> checkType)
      where
        checkSlot = case Map.lookup slot expected of
          Nothing ->
            failure
              ( brickIdentifier
                  <> " dependencies."
                  <> slot
                  <> ": unknown slot (valid: "
                  <> T.intercalate ", " (Map.keys expected)
                  <> ")"
              )
          Just expectedRep -> pure expectedRep
        checkOrder = case Map.lookup target positions of
          Nothing ->
            failure
              (brickIdentifier <> " dependencies." <> slot <> ": unknown brick " <> target)
          Just targetPosition ->
            if targetPosition >= index
              then
                failure
                  ( brickIdentifier
                      <> " dependencies."
                      <> slot
                      <> ": must reference an earlier brick, "
                      <> target
                      <> " comes later"
                  )
              else valid
        checkType
          | Just targetPosition <- Map.lookup target positions
          , targetPosition < index =
              case (Map.lookup slot expected, Map.lookup target outputReps) of
                (Just wantRep, Just actualRep) ->
                  if wantRep /= actualRep
                    then
                      failure
                        ( brickIdentifier
                            <> " dependencies."
                            <> slot
                            <> ": expected "
                            <> typeName wantRep
                            <> ", brick "
                            <> target
                            <> " produces "
                            <> typeName actualRep
                        )
                    else valid
                _ -> valid
          | otherwise = valid
