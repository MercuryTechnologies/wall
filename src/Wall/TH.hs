module Wall.TH (
  deriveDependencies,
  module Wall,
) where

import Data.Char (isLower, isUpper)
import Data.List (find, intersect, maximumBy)
import Data.Ord (comparing)
import Language.Haskell.TH

import Wall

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
      (deriveSlots (map (\(fieldName, _strictness, fieldType) -> (nameBase fieldName, fieldType)) fields))
  argNames <-
    traverse
      (\index -> newName ("ref" ++ show (index :: Int)))
      [0 .. length slots - 1]
  dependenciesMap <- newName "dependenciesMap"
  let typeBase = nameBase targetName
      smartName = mkName (lowerFirst typeBase)
      signatureType =
        foldr
          ((AppT . AppT ArrowT . AppT (ConT ''BrickRef)) . snd)
          (AppT (ConT ''Dependencies) (ConT targetName))
          slots
      smartBody =
        LamE (map VarP argNames) $
          AppE (VarE 'mkDependenciesUnchecked) $
            ListE
              ( zipWith
                  ( \(slot, _fieldType) argName ->
                      TupE
                        [ Just (AppE (VarE 'mkText) (LitE (StringL slot)))
                        , Just (AppE (VarE 'mortarOf) (VarE argName))
                        ]
                  )
                  slots
                  argNames
              )
      fieldAtExpression slot fieldType =
        AppE
          ( AppE
              (AppTypeE (VarE 'fieldAt) fieldType)
              (AppE (VarE 'mkText) (LitE (StringL slot)))
          )
          (VarE dependenciesMap)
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
      slotEntry (slot, fieldType) =
        TupE
          [ Just (AppE (VarE 'mkText) (LitE (StringL slot)))
          , Just
              ( AppE
                  (VarE 'someRep)
                  (SigE (ConE 'Proxy) (AppT (ConT ''Proxy) fieldType))
              )
          ]
      instanceDec =
        InstanceD
          Nothing
          []
          (AppT (ConT ''HasDependencies) (ConT targetName))
          [ FunD
              'dependencyFields
              [Clause [WildP] (NormalB (ListE (map slotEntry slots))) []]
          , FunD 'buildDependencies [Clause [] (NormalB buildBody) []]
          ]
  pure
    [ SigD smartName signatureType
    , FunD smartName [Clause [] (NormalB smartBody) []]
    , instanceDec
    ]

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
