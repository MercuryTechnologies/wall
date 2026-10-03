module Wall.TH (
  mkDeps,
  module Wall,
) where

import Wall

import Data.Char (isLower, isUpper, toLower)
import Data.List (intersect, maximumBy)
import Data.Ord (comparing)
import Language.Haskell.TH

--------------------------------------------------------------------------------
-- mkDeps: DepSpec instances + smart constructors for dependency records
--------------------------------------------------------------------------------

mkDeps :: Name -> Q [Dec]
mkDeps tyName = do
  info <- reify tyName
  (ctorName, fields) <- case info of
    TyConI (DataD _ _ _ _ [RecC c fs] _) -> pure (c, fs)
    TyConI (NewtypeD _ _ _ _ (RecC c fs) _) -> pure (c, fs)
    _ ->
      fail
        ( "mkDeps "
            <> show tyName
            <> ": "
            <> "expected a single-constructor record"
        )
  slots <- either fail pure (deriveSlots [(nameBase fn, ty) | (fn, _strictness, ty) <- fields])
  let tyBase = nameBase tyName
  prefix <- case stripSuffix "Dep" tyBase of
    Nothing -> fail ("mkDeps " <> tyBase <> ": dependency records must be named XyzDep")
    Just p -> pure (lowerFirst p)
  let smartName = mkName (prefix ++ "Deps")
      sigTy =
        foldr
          (\ty r -> AppT (AppT ArrowT (AppT (ConT ''NodeRef) ty)) r)
          (AppT (ConT ''Deps) (ConT tyName))
          (map snd slots)
      argNames = [mkName ("a" ++ show i) | (i, _) <- zip [0 :: Int ..] slots]
      smartBody =
        LamE (map VarP argNames) $
          AppE (VarE 'mkDepsUnchecked) $
            ListE
              [ TupE
                  [ Just (AppE (VarE 'mkText) (LitE (StringL slot)))
                  , Just (AppE (VarE 'edgeOf) (VarE a))
                  ]
              | ((slot, _ty), a) <- zip slots argNames
              ]
      m = mkName "m0"
      fieldAtExp slot ty =
        AppE
          (AppE (AppTypeE (VarE 'fieldAt) ty) (AppE (VarE 'mkText) (LitE (StringL slot))))
          (VarE m)
      fieldExps' = [fieldAtExp slot ty | (slot, ty) <- slots]
      buildBody = LamE [VarP m] $
        case fieldExps' of
          [] -> AppE (VarE 'pure) (ConE ctorName)
          (fe0 : fes) ->
            foldl
              (\acc fe -> InfixE (Just acc) (VarE '(<*>)) (Just fe))
              (InfixE (Just (ConE ctorName)) (VarE '(<$>)) (Just fe0))
              fes
      slotEntry (slot, ty) =
        TupE
          [ Just (AppE (VarE 'mkText) (LitE (StringL slot)))
          , Just (AppE (VarE 'someRep) (SigE (ConE 'Proxy) (AppT (ConT ''Proxy) ty)))
          ]
      inst =
        InstanceD
          Nothing
          []
          (AppT (ConT ''DepSpec) (ConT tyName))
          [ FunD 'depFields [Clause [WildP] (NormalB (ListE (map slotEntry slots))) []]
          , FunD 'buildDeps [Clause [] (NormalB buildBody) []]
          ]
  pure
    [ SigD smartName sigTy
    , FunD smartName [Clause [] (NormalB smartBody) []]
    , inst
    ]

deriveSlots :: [(String, b)] -> Either String [(String, b)]
deriveSlots fields = do
  candidateSets <- traverse candidatesOf fields
  let common = foldr1 intersect candidateSets
  prefix <- case common of
    [] ->
      Left
        ( "mkDeps: no common CamelCase prefix across fields "
            <> unwords (map fst fields)
        )
    _ -> Right (maximumBy (comparing length) common)
  slots <- traverse (\(nm, ty) -> pure (lowerFirst (drop (length prefix) nm), ty)) fields
  case [s | s <- map fst slots, length (filter ((== s) . fst) slots) > 1] of
    (d : _) -> Left ("mkDeps: derived slot names collide on " <> d)
    [] -> Right slots
  where
    candidatesOf (nm, _) =
      let cs =
            [ take i nm
            | i <- [1 .. length nm - 1]
            , isLower (nm !! (i - 1))
            , isUpper (nm !! i)
            ]
       in if null cs
            then Left ("mkDeps: cannot derive a slot for field " <> nm <> " (expected a prefix like \"xxYyy\")")
            else Right cs

--------------------------------------------------------------------------------
-- helpers
--------------------------------------------------------------------------------

lowerFirst :: String -> String
lowerFirst (c : cs) = toLower c : cs
lowerFirst [] = []

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix s =
  let n = length suffix
      (front, back) = splitAt (length s - n) s
   in if back == suffix && not (null front) then Just front else Nothing
