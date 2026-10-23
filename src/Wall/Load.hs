{-# LANGUAGE RoleAnnotations #-}

-- | Validates plans against a registry without running any masons.
module Wall.Load (
  Loaded,
  LoadedBrick (..),
  LoadFailure (..),
  loadedPlan,
  loadedBricks,
  loadedOutputs,
  load,
  loadPlan,
  validatePlan,
  checkOutputs,
  describeLoadFailure,
) where

import Data.Aeson (FromJSON (..), Result (..), ToJSON, fromJSON)
import Data.Foldable (for_)
import Data.List (nub, nubBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Typeable)
import Type.Reflection (SomeTypeRep)

import Wall.Brick (Brick (..), BrickKey (..), UniqueKey, uniquePartsText, uniquesFor)
import Wall.Dependencies (Bond (..), BrickId (..), HasDependencies, Slot (..), SlotArity (..), Unscoped)
import Wall.Layout (Layout (..), OutputRoot (..), Outputs, OutputsProblem (..), describeOutputsProblem, noOutput, outputsRoots, unscopeOutputs)
import Wall.Plan (Laid (..), Plan (..))
import Wall.Registry (Registry, SomeBrick (..), brickDependencyFields, describeRegistryProblem, registryLookup, registryProblems, someBrickOutputRep, typeName)
import Wall.Validation (Validation (..), failure, getValidation, valid, validates)

-- | A validated plan entry with its decoded input and resolved dependencies.
data LoadedBrick
  = forall i d o.
  ( Typeable i
  , Typeable d
  , Typeable o
  , ToJSON i
  , FromJSON i
  , ToJSON o
  , HasDependencies d
  ) =>
  LoadedBrick
  { loadedId :: Text
  , loadedBrick :: Brick i d o
  , loadedInput :: i
  , loadedDependencies :: Map Text (Bond BrickId)
  }

{- | A plan that passed validation.
It runs only with masons for the same @app@ and can be run repeatedly.
-}
data Loaded app a = Loaded
  { loadedPlan :: Plan
  -- ^ The plan that was loaded.
  , loadedBricks :: [LoadedBrick]
  -- ^ Validated entries in execution order.
  , loadedOutputs :: Outputs Unscoped a
  -- ^ The typed values a run returns.
  }

type role Loaded nominal representational

-- | Why a plan or layout did not load.
data LoadFailure
  = -- | The registry or plan is invalid.
    LoadInvalid (NonEmpty Text)
  | -- | The plan is valid but the requested outputs do not match it.
    LoadOutputsMismatch (NonEmpty OutputsProblem)
  deriving stock (Show, Eq)

-- | Renders each load error as text.
describeLoadFailure :: LoadFailure -> NonEmpty Text
describeLoadFailure = \case
  LoadInvalid errors -> errors
  LoadOutputsMismatch problems -> fmap describeOutputsProblem problems

-- | Loads a layout's plan and also checks its outputs against the plan.
load :: Registry app -> Layout a -> Either LoadFailure (Loaded app a)
load registry (Layout plan outputs) = loadWith registry plan outputs

-- | Validates a plan against a registry without running masons.
loadPlan :: Registry app -> Plan -> Either (NonEmpty Text) (Loaded app ())
loadPlan registry plan = case loadWith registry plan noOutput of
  Left (LoadInvalid errors) -> Left errors
  Left (LoadOutputsMismatch problems) -> Left (fmap describeOutputsProblem problems)
  Right loaded -> Right loaded

loadWith :: Registry app -> Plan -> Outputs s a -> Either LoadFailure (Loaded app a)
loadWith registry plan outputs = do
  entries <- either (Left . LoadInvalid) Right (getValidation (validatePlan registry plan))
  either (Left . LoadOutputsMismatch) Right (checkOutputs registry plan outputs)
  pure Loaded {loadedPlan = plan, loadedBricks = entries, loadedOutputs = unscopeOutputs outputs}

-- | Checks the registry, then brick keys, inputs, ids, unique keys, dependency slots, types and ordering, and each brick's input validation.
validatePlan :: Registry app -> Plan -> Validation (NonEmpty Text) [LoadedBrick]
validatePlan registry plan = case registryProblems registry of
  problem : problems -> Validation (Left (fmap describeRegistryProblem (problem :| problems)))
  [] -> case getValidation entries of
    Left errors -> Validation (Left errors)
    Right loadeds -> loadeds <$ for_ (duplicateUniqueKeys loadeds) failure
  where
    entries =
      (\_ checked -> checked)
        <$> traverse
          (\identifier -> failure ("laid " <> identifier <> ": duplicate brick id"))
          repeatedIds
        <*> traverse
          (checkLaid registry outputReps positions)
          (zip [0 :: Int ..] laids)
    laids = planLaid plan
    repeatedIds =
      map
        fst
        ( filter
            (\(_, count) -> count > 1)
            (Map.toList (Map.fromListWith (+) (map (\laid -> (laidId laid, 1 :: Int)) laids)))
        )
    outputReps = outputRepsOf registry plan
    positions =
      Map.fromList (zip (map laidId laids) [0 :: Int ..])

outputRepsOf :: Registry app -> Plan -> Map Text SomeTypeRep
outputRepsOf registry plan =
  Map.fromList
    ( mapMaybe
        ( \laid -> case Map.lookup (laidBrick laid) bricks of
            Just entry -> Just (laidId laid, someBrickOutputRep entry)
            Nothing -> Nothing
        )
        (planLaid plan)
    )
  where
    bricks = registryLookup registry

duplicateUniqueKeys :: [LoadedBrick] -> [Text]
duplicateUniqueKeys =
  map problem
    . nubBy (\left right -> (collisionLater left, collisionFirst left) == (collisionLater right, collisionFirst right))
    . concatMap collisions
    . Map.toList
    . Map.fromListWith (flip (<>))
    . concatMap owners
  where
    owners LoadedBrick {loadedId, loadedBrick, loadedInput, loadedDependencies} =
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
  Registry app ->
  Map Text SomeTypeRep ->
  Map Text Int ->
  (Int, Laid) ->
  Validation (NonEmpty Text) LoadedBrick
checkLaid registry outputReps positions (index, laid) =
  case Map.lookup (laidBrick laid) (registryLookup registry) of
    Nothing ->
      failure
        ("laid " <> laidId laid <> ": unknown brick " <> brickKeyText (laidBrick laid))
    Just (SomeBrick brick) ->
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
              LoadedBrick
                { loadedId = laidId laid
                , loadedBrick = brick
                , loadedInput = parsedInput
                , loadedDependencies = checkedBonds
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

compactInputErrors :: NonEmpty Text -> Text
compactInputErrors = T.intercalate "; " . NE.toList

-- | Checks that each output brick is in the plan and of the expected type.
checkOutputs :: Registry app -> Plan -> Outputs s t -> Either (NonEmpty OutputsProblem) ()
checkOutputs registry plan outputs = case concatMap problem (outputsRoots outputs) of
  [] -> Right ()
  first : rest -> Left (first :| rest)
  where
    reps = outputRepsOf registry plan
    problem OutputRoot {outputRootBrick, outputRootRep} = case Map.lookup (brickIdText outputRootBrick) reps of
      Nothing -> [OutputsUnknownBrick outputRootBrick]
      Just actual
        | actual /= outputRootRep -> [OutputsTypeMismatch outputRootBrick outputRootRep actual]
        | otherwise -> []
