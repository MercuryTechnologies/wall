module Wall.Load (
  Loaded (..),
  loadPlan,
  validatePlan,
  checkOutputs,
) where

import Data.Aeson (FromJSON (..), Result (..), ToJSON, encode, fromJSON)
import Data.Foldable (for_)
import Data.List (nub, nubBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep)

import Wall.Brick (Brick (..), BrickKey (..), UniqueKey, uniquePartsText, uniquesFor)
import Wall.Dependencies (Bond (..), BrickId (..), HasDependencies, Slot (..), SlotArity (..))
import Wall.Layout (Outputs, OutputsProblem (..), outputsRoots)
import Wall.Plan (Laid (..), Plan (..))
import Wall.Registry (BrickRegistry (..), Capability, SomeBrick (..), brickDependencyFields, typeName)
import Wall.Validation (Validation (..), failure, getValidation, valid, validates)

data Loaded env
  = forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , ToJSON o
  , ToJSON e
  , HasDependencies d
  ) =>
  Loaded
  { loadedId :: Text
  , loadedBrick :: Brick i d e c o
  , loadedInput :: i
  , loadedDependencies :: Map Text (Bond BrickId)
  , loadedCapability :: Capability env c
  }

loadPlan :: BrickRegistry env -> Plan -> Either (NonEmpty Text) [Loaded env]
loadPlan registry = getValidation . validatePlan registry

validatePlan :: BrickRegistry env -> Plan -> Validation (NonEmpty Text) [Loaded env]
validatePlan registry plan = case getValidation entries of
  Left errors -> Validation (Left errors)
  Right loadeds -> loadeds <$ for_ (duplicateUniqueKeys loadeds) failure
  where
    entries =
      (\_ _ checked -> checked)
        <$> traverse
          (\identifier -> failure ("laid " <> identifier <> ": duplicate brick id"))
          repeatedIds
        <*> traverse
          (\rootId -> failure ("roots: unknown brick id " <> rootId))
          unknownRoots
        <*> traverse
          (checkLaid registry outputReps positions)
          (zip [0 :: Int ..] laids)
    laids = planLaid plan
    unknownRoots = filter (`notElem` map laidId laids) (planRoots plan)
    repeatedIds =
      map
        fst
        ( filter
            (\(_, count) -> count > 1)
            (Map.toList (Map.fromListWith (+) (map (\laid -> (laidId laid, 1 :: Int)) laids)))
        )
    outputReps =
      Map.fromList
        ( mapMaybe
            ( \laid -> case Map.lookup (laidBrick laid) (registryBricks registry) of
                Just (SomeBrick _ _ outputRep _) -> Just (laidId laid, outputRep)
                Nothing -> Nothing
            )
            laids
        )
    positions =
      Map.fromList (zip (map laidId laids) [0 :: Int ..])

duplicateUniqueKeys :: [Loaded env] -> [Text]
duplicateUniqueKeys =
  map problem
    . nubBy (\left right -> (collisionLater left, collisionFirst left) == (collisionLater right, collisionFirst right))
    . concatMap collisions
    . Map.toList
    . Map.fromListWith (flip (<>))
    . concatMap owners
  where
    owners Loaded {loadedId, loadedBrick, loadedInput, loadedDependencies} =
      case uniquesFor loadedBrick loadedInput loadedDependencies of
        Left _ -> []
        Right uniqueKeys ->
          map (\uniqueKey -> ((brickKey loadedBrick, uniqueKey), loadedId :| [])) (nub uniqueKeys)
    collisions ((_, uniqueKey), first :| rest) = map (\later -> Collision later first uniqueKey) rest
    problem Collision {collisionLater, collisionFirst, collisionKey} =
      "laid "
        <> collisionLater
        <> ": duplicate unique key "
        <> uniquePartsText collisionKey
        <> " (already laid "
        <> collisionFirst
        <> ")"

data Collision = Collision
  { collisionLater :: Text
  , collisionFirst :: Text
  , collisionKey :: UniqueKey
  }

checkLaid ::
  BrickRegistry env ->
  Map Text SomeTypeRep ->
  Map Text Int ->
  (Int, Laid) ->
  Validation (NonEmpty Text) (Loaded env)
checkLaid registry outputReps positions (index, laid) =
  case Map.lookup (laidBrick laid) (registryBricks registry) of
    Nothing ->
      failure
        ("laid " <> laidId laid <> ": unknown brick " <> brickKeyText (laidBrick laid))
    Just (SomeBrick brick _example _outputRep capability) ->
      let input = validates $ case fromJSON (laidInputs laid) of
            Error err ->
              Left ("laid " <> laidId laid <> ": invalid inputs: " <> T.pack err)
            Success parsedInput -> Right parsedInput
          checkedInput = case getValidation input of
            Left _ -> input
            Right parsedInput -> case getValidation (brickInputValidation brick parsedInput) of
              Left errs ->
                failure (laidId laid <> ": invalid input: " <> compactInputErrors errs)
              Right () -> input
          expected = Map.fromList (brickDependencyFields brick)
          provided = laidDependencies laid
          missing =
            filter (\slot -> not (Map.member slot provided)) (Map.keys expected)
          missingErrs =
            for_ missing $ \slot ->
              failure (laidId laid <> " dependencies." <> slot <> ": missing")
          bonds =
            Map.traverseWithKey
              (checkEdge index (laidId laid) expected outputReps positions)
              provided
       in ( \parsedInput () checkedBonds ->
              Loaded
                { loadedId = laidId laid
                , loadedBrick = brick
                , loadedInput = parsedInput
                , loadedDependencies = checkedBonds
                , loadedCapability = capability
                }
          )
            <$> checkedInput
            <*> missingErrs
            <*> bonds
  where
    checkEdge index laidIdentifier expected outputReps positions slot provided =
      case Map.lookup slot expected of
        Nothing ->
          failure
            ( prefix
                <> ": unknown slot (valid: "
                <> T.intercalate ", " (Map.keys expected)
                <> ")"
            )
        Just Slot {slotArity, slotRep} -> case (slotArity, provided) of
          (SlotOne, Single target) -> Single <$> checkTarget prefix slotRep target
          (SlotMany, Course targets) ->
            Course
              <$> traverse
                ( \(position, target) ->
                    checkTarget (prefix <> "[" <> T.pack (show position) <> "]") slotRep target
                )
                (zip [0 :: Int ..] targets)
          (SlotOne, Course _) -> failure (prefix <> ": expected one brick id, got a list")
          (SlotMany, Single _) -> failure (prefix <> ": expected a list of brick ids")
      where
        prefix = laidIdentifier <> " dependencies." <> slot
        checkTarget label wantRep target =
          BrickId target <$ (checkOrder *> checkType)
          where
            checkOrder = case Map.lookup target positions of
              Nothing -> failure (label <> ": unknown brick " <> target)
              Just targetPosition ->
                if targetPosition >= index
                  then
                    failure
                      ( label
                          <> ": must reference an earlier brick, "
                          <> target
                          <> " comes later"
                      )
                  else valid
            checkType
              | Just targetPosition <- Map.lookup target positions
              , targetPosition < index =
                  case Map.lookup target outputReps of
                    Just actualRep
                      | wantRep /= actualRep ->
                          failure
                            ( label
                                <> ": expected "
                                <> typeName wantRep
                                <> ", brick "
                                <> target
                                <> " produces "
                                <> typeName actualRep
                            )
                    _ -> valid
              | otherwise = valid

compactInputErrors :: (ToJSON e) => NonEmpty e -> Text
compactInputErrors = TL.toStrict . TLE.decodeUtf8 . encode

checkOutputs :: BrickRegistry env -> Plan -> Outputs t -> Either (NonEmpty OutputsProblem) ()
checkOutputs registry plan outputs = case concatMap problem (outputsRoots outputs) of
  [] -> Right ()
  first : rest -> Left (first :| rest)
  where
    reps =
      Map.fromList
        ( mapMaybe
            ( \laid -> case Map.lookup (laidBrick laid) (registryBricks registry) of
                Just (SomeBrick _ _ outputRep _) -> Just (laidId laid, outputRep)
                Nothing -> Nothing
            )
            (planLaid plan)
        )
    known = map laidId (planLaid plan)
    problem (identifier, expected)
      | identifier `notElem` known = [OutputsUnknownRoot identifier]
      | otherwise = case Map.lookup identifier reps of
          Just actual | actual /= expected -> [OutputsTypeMismatch identifier expected actual]
          _ -> []
