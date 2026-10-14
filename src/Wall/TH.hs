module Wall.TH (
  deriveDependencies,
  module Wall,
) where

import Data.Char (isLower, isUpper)
import Data.List (find, intersect, maximumBy)
import Data.Ord (comparing)
import Language.Haskell.TH

import Wall
import Wall.Dependencies (bondMany, bondOne, referenceAt, referencesAt)

deriveDependencies :: Name -> Q [Dec]
deriveDependencies targetName = do
  info <- reify targetName
  (constructorName, fields) <- case info of
    TyConI (DataD _ _ _ _ [RecC constructor recordFields] _) ->
      pure (constructor, recordFields)
    TyConI (NewtypeD _ _ _ _ (RecC constructor recordFields) _) ->
      pure (constructor, recordFields)
    _ ->
      fail
        ( "deriveDependencies "
            <> show targetName
            <> ": expected a single-constructor record"
        )
  slots <-
    either
      fail
      pure
      (deriveSlots (map (\(fieldName, _strictness, fieldType) -> (nameBase fieldName, slotShape fieldType)) fields))
  argNames <-
    traverse
      (\index -> newName ("ref" ++ show (index :: Int)))
      [0 .. length slots - 1]
  dependenciesMap <- newName "dependenciesMap"
  let parameterType = \case
        (SlotOne, elementType) -> AppT (ConT ''BrickReference) elementType
        (SlotMany, elementType) -> AppT ListT (AppT (ConT ''BrickReference) elementType)
      referenceType = case map (parameterType . snd) slots of
        [single] -> single
        parameterTypes -> foldl AppT (TupleT (length parameterTypes)) parameterTypes
      argumentPattern = case argNames of
        [single] -> VarP single
        _ -> TupP (map VarP argNames)
      bondFunction = \case
        SlotOne -> 'bondOne
        SlotMany -> 'bondMany
      smartBody =
        LamE [argumentPattern] $
          AppE (VarE 'mkDependenciesUnchecked) $
            ListE
              ( zipWith
                  ( \(slot, (arity, _elementType)) argName ->
                      TupE
                        [ Just (AppE (VarE 'mkText) (LitE (StringL slot)))
                        , Just (AppE (VarE (bondFunction arity)) (VarE argName))
                        ]
                  )
                  slots
                  argNames
              )
      fieldFunction = \case
        SlotOne -> 'fieldAt
        SlotMany -> 'fieldsAt
      fieldAtExpression slot (arity, elementType) =
        AppE
          ( AppE
              (AppTypeE (VarE (fieldFunction arity)) elementType)
              (AppE (VarE 'mkText) (LitE (StringL slot)))
          )
          (VarE dependenciesMap)
      arityConstructor = \case
        SlotOne -> 'SlotOne
        SlotMany -> 'SlotMany
      buildBody =
        LamE [VarP dependenciesMap] $
          case map (uncurry fieldAtExpression) slots of
            [] -> AppE (VarE 'pure) (ConE constructorName)
            (firstExpression : restExpressions) ->
              foldl
                ( \accumulator expression ->
                    InfixE (Just accumulator) (VarE '(<*>)) (Just expression)
                )
                (InfixE (Just (ConE constructorName)) (VarE '(<$>)) (Just firstExpression))
                restExpressions
      referenceFunction = \case
        SlotOne -> 'referenceAt
        SlotMany -> 'referencesAt
      referenceAtExpression slot (arity, _elementType) =
        AppE
          (AppE (VarE (referenceFunction arity)) (AppE (VarE 'mkText) (LitE (StringL slot))))
          (VarE dependenciesMap)
      referencesBody =
        LamE [VarP dependenciesMap] $
          case map (uncurry referenceAtExpression) slots of
            [] -> AppE (VarE 'pure) (ConE '())
            [single] -> single
            (firstExpression : restExpressions) ->
              foldl
                ( \accumulator expression ->
                    InfixE (Just accumulator) (VarE '(<*>)) (Just expression)
                )
                (InfixE (Just (ConE (tupleDataName (length slots)))) (VarE '(<$>)) (Just firstExpression))
                restExpressions
      slotEntry (slot, (arity, elementType)) =
        TupE
          [ Just (AppE (VarE 'mkText) (LitE (StringL slot)))
          , Just
              ( AppE
                  (AppE (ConE 'Slot) (ConE (arityConstructor arity)))
                  ( AppE
                      (VarE 'someRep)
                      (SigE (ConE 'Proxy) (AppT (ConT ''Proxy) elementType))
                  )
              )
          ]
      instanceDec =
        InstanceD
          Nothing
          []
          (AppT (ConT ''HasDependencies) (ConT targetName))
          [ TySynInstD
              ( TySynEqn
                  Nothing
                  (AppT (ConT ''PositionalReference) (ConT targetName))
                  referenceType
              )
          , FunD 'positionalDependencies [Clause [] (NormalB smartBody) []]
          , FunD 'dependencyReferences [Clause [WildP] (NormalB referencesBody) []]
          , FunD
              'dependencyFields
              [Clause [WildP] (NormalB (ListE (map slotEntry slots))) []]
          , FunD 'buildDependencies [Clause [] (NormalB buildBody) []]
          ]
  pure
    [instanceDec]

slotShape :: Type -> (SlotArity, Type)
slotShape = \case
  AppT ListT elementType -> (SlotMany, elementType)
  AppT (ConT listName) elementType | listName == ''[] -> (SlotMany, elementType)
  fieldType -> (SlotOne, fieldType)

deriveSlots :: [(String, b)] -> Either String [(String, b)]
deriveSlots fields = do
  candidateSets <- traverse candidatesOf fields
  let common = foldr1 intersect candidateSets
  prefix <- case common of
    [] ->
      Left
        ( "deriveDependencies: no common CamelCase prefix across fields "
            <> unwords (map fst fields)
        )
    _ -> Right (maximumBy (comparing length) common)
  let slots =
        map
          (\(fieldName, fieldType) -> (lowerFirst (drop (length prefix) fieldName), fieldType))
          fields
      slotNames = map fst slots
  case find (\slotName -> length (filter (== slotName) slotNames) > 1) slotNames of
    Just slotName -> Left ("deriveDependencies: derived slot names collide on " <> slotName)
    Nothing -> Right slots
  where
    candidatesOf (fieldName, _) =
      let boundaries =
            filter
              (\index -> isLower (fieldName !! (index - 1)) && isUpper (fieldName !! index))
              [1 .. length fieldName - 1]
          candidates = map (`take` fieldName) boundaries
       in if null candidates
            then
              Left
                ( "deriveDependencies: cannot derive a slot for field "
                    <> fieldName
                    <> " (expected a prefix like \"xxYyy\")"
                )
            else Right candidates
