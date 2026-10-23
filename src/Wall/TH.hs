{- | Template Haskell helpers for dependencies records and registries.
The calling module needs @TemplateHaskell@, @TypeFamilies@ and @TypeApplications@.
-}
module Wall.TH (
  deriveDependencies,
  deriveDependenciesWith,
  deriveRegistry,
  composeRegistry,
  module Wall,
) where

import Control.Monad (when)
import Data.Char (toUpper)
import Data.Foldable (for_)
import Data.List (find, isPrefixOf, isSuffixOf)
import Data.Text (Text)
import Language.Haskell.TH

import Wall
import Wall.Dependencies (bondMany, bondOne, referenceAt, referencesAt)
import Wall.Internal (combineMasons, combineRegistries, retagMasons, retagRegistry)

{- | Generate a 'HasDependencies' instance and a references record for a single-constructor record.
The slot name written to JSON is the field name, so renaming a field renames the slot, and a list-valued field is a many slot.
Fails on a record with no fields (use @()@ for a brick without dependencies) and on colliding slot names.

> deriveDependencies ''GreetingDependencies

generates @GreetingReferences s@ with a @recipientRef@ field per field @recipient@.
A record with exactly one plain (non-list) field generates no references type: @lay@ takes that reference directly.
The references type name replaces a @Dependencies@ suffix with @References@, or @Deps@ with @Refs@, and otherwise appends @References@.
-}
deriveDependencies :: Name -> Q [Dec]
deriveDependencies = deriveDependenciesWith ""

{- | Like 'deriveDependencies', but strips a shared field prefix from slot names.

> deriveDependenciesWith "greeting" ''GreetingDependencies

turns the field @greetingRecipient@ into the slot @recipient@.
-}
deriveDependenciesWith :: String -> Name -> Q [Dec]
deriveDependenciesWith prefix targetName = do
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
  when (null fields) $
    fail
      ( "deriveDependencies "
          <> show targetName
          <> ": no fields; use () for a brick without dependencies"
      )
  slots <-
    either
      fail
      pure
      (traverse slotFor fields)
  let slotNames = map (\(_, slot, _) -> slot) slots
  case find (\slotName -> length (filter (== slotName) slotNames) > 1) slotNames of
    Just slotName -> fail ("deriveDependencies: derived slot names collide on " <> slotName)
    Nothing -> pure ()
  argNames <-
    traverse
      (\index -> newName ("reference" ++ show (index :: Int)))
      [0 .. length slots - 1]
  dependenciesMap <- newName "dependenciesMap"
  let scopeName = mkName "s"
      referencesName = mkName (referencesTypeName (nameBase targetName))
      referenceFieldName fieldName = mkName (nameBase fieldName ++ "Ref")
      scoped = AppT (AppT (ConT ''BrickReference) (VarT scopeName))
      referenceFieldType = \case
        (SlotOne, elementType) -> scoped elementType
        (SlotMany, elementType) -> AppT ListT (scoped elementType)
      noBang = Bang NoSourceUnpackedness NoSourceStrictness
      referencesDec =
        DataD
          []
          referencesName
          [PlainTV scopeName BndrReq]
          Nothing
          [ RecC
              referencesName
              ( map
                  (\(fieldName, _slot, shape) -> (referenceFieldName fieldName, noBang, referenceFieldType shape))
                  slots
              )
          ]
          []
      bareElementType = case slots of
        [(_, _, (SlotOne, elementType))] -> Just elementType
        _ -> Nothing
      referencesPattern = case (bareElementType, argNames) of
        (Just _, [argName]) -> VarP argName
        _ -> ConP referencesName [] (map VarP argNames)
      bondFunction = \case
        SlotOne -> 'bondOne
        SlotMany -> 'bondMany
      textOf slot = AppE (VarE 'mkText) (LitE (StringL slot))
      toDependenciesBody =
        AppE (VarE 'mkDependenciesUnchecked) $
          ListE $
            zipWith
              ( \(_, slot, (arity, _)) argName ->
                  TupE
                    [ Just (textOf slot)
                    , Just (AppE (VarE (bondFunction arity)) (VarE argName))
                    ]
              )
              slots
              argNames
      applicativeChain constructor expressions = case expressions of
        [] -> AppE (VarE 'pure) constructor
        (firstExpression : restExpressions) ->
          foldl
            (\accumulator expression -> InfixE (Just accumulator) (VarE '(<*>)) (Just expression))
            (InfixE (Just constructor) (VarE '(<$>)) (Just firstExpression))
            restExpressions
      fieldFunction = \case
        SlotOne -> 'fieldAt
        SlotMany -> 'fieldsAt
      fieldAtExpression (slot, (arity, elementType)) =
        AppE
          (AppE (AppTypeE (VarE (fieldFunction arity)) elementType) (textOf slot))
          (VarE dependenciesMap)
      buildBody =
        LamE [VarP dependenciesMap] $
          applicativeChain
            (ConE constructorName)
            (map (\(_, slot, shape) -> fieldAtExpression (slot, shape)) slots)
      referenceFunction = \case
        SlotOne -> 'referenceAt
        SlotMany -> 'referencesAt
      referenceAtExpression (slot, (arity, _elementType)) =
        AppE (AppE (VarE (referenceFunction arity)) (textOf slot)) (VarE dependenciesMap)
      referencesBody = case (bareElementType, slots) of
        (Just _, [(_, slot, shape)]) ->
          LamE [VarP dependenciesMap] (referenceAtExpression (slot, shape))
        _ ->
          LamE [VarP dependenciesMap] $
            applicativeChain
              (ConE referencesName)
              (map (\(_, slot, shape) -> referenceAtExpression (slot, shape)) slots)
      referencesRhs = case bareElementType of
        Just elementType -> scoped elementType
        Nothing -> AppT (ConT referencesName) (VarT scopeName)
      arityConstructor = \case
        SlotOne -> 'SlotOne
        SlotMany -> 'SlotMany
      slotEntry (slot, (arity, elementType)) =
        TupE
          [ Just (textOf slot)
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
                  (AppT (AppT (ConT ''References) (ConT targetName)) (VarT scopeName))
                  referencesRhs
              )
          , FunD 'toDependencies [Clause [referencesPattern] (NormalB toDependenciesBody) []]
          , FunD 'dependencyReferences [Clause [WildP] (NormalB referencesBody) []]
          , FunD
              'dependencyFields
              [Clause [WildP] (NormalB (ListE (map (\(_, slot, shape) -> slotEntry (slot, shape)) slots))) []]
          , FunD 'buildDependencies [Clause [] (NormalB buildBody) []]
          ]
  pure (maybe [referencesDec] (const []) bareElementType <> [instanceDec])
  where
    slotFor (fieldName, _strictness, fieldType) = do
      slot <- slotName (nameBase fieldName)
      pure (fieldName, slot, slotShape fieldType)
    slotName base
      | null prefix = Right base
      | prefix `isPrefixOf` base && length base > length prefix =
          Right (lowerFirst (drop (length prefix) base))
      | otherwise =
          Left
            ( "deriveDependenciesWith: field "
                <> base
                <> " does not start with prefix \""
                <> prefix
                <> "\""
            )

referencesTypeName :: String -> String
referencesTypeName base
  | "Dependencies" `isSuffixOf` base = take (length base - length ("Dependencies" :: String)) base <> "References"
  | "Deps" `isSuffixOf` base = take (length base - length ("Deps" :: String)) base <> "Refs"
  | otherwise = base <> "References"

upperFirst :: String -> String
upperFirst (character : rest) = toUpper character : rest
upperFirst [] = []

{- | Generate a registry for the listed bricks, which need monomorphic signatures @Brick input dependencies output@.
Adding a brick adds a required field. Keep one registry per module, since generated field names can clash.

> deriveRegistry "App" ['brickA, 'brickB]

generates the tag @App@, the record @AppMasons m@ with a required field
@masonBrickA :: Input -> Dependencies -> m (Either Text Output)@ per brick,
@appRegistry :: Registry App@, @appMasons :: AppMasons m -> Masons App m@ and an 'IsRegistry' instance.
-}
deriveRegistry :: String -> [Name] -> Q [Dec]
deriveRegistry catalogName brickNames = do
  when (null catalogName) $ fail "deriveRegistry: empty catalog name"
  when (null brickNames) $ fail "deriveRegistry: no bricks listed"
  signatures <- traverse brickSignature brickNames
  let tagName = mkName catalogName
      masonsTypeName = mkName (catalogName <> "Masons")
      registryName = mkName (lowerFirst catalogName <> "Registry")
      masonsFunctionName = mkName (lowerFirst catalogName <> "Masons")
      monadName = mkName "m"
      argumentName = mkName "masons"
      fieldNameFor brickName = mkName ("mason" <> upperFirst (nameBase brickName))
      noBang = Bang NoSourceUnpackedness NoSourceStrictness
      masonType (inputType, dependenciesType, outputType) =
        AppT
          (AppT ArrowT inputType)
          ( AppT
              (AppT ArrowT dependenciesType)
              ( AppT
                  (VarT monadName)
                  (AppT (AppT (ConT ''Either) (ConT ''Text)) outputType)
              )
          )
      tagDec = DataD [] tagName [] Nothing [] []
      masonsDec =
        DataD
          []
          masonsTypeName
          [PlainTV monadName BndrReq]
          Nothing
          [ RecC
              masonsTypeName
              ( map
                  (\(brickName, types) -> (fieldNameFor brickName, noBang, masonType types))
                  signatures
              )
          ]
          []
      registrySig = SigD registryName (AppT (ConT ''Registry) (ConT tagName))
      registryDec =
        ValD
          (VarP registryName)
          ( NormalB
              ( AppE
                  (VarE 'mkRegistry)
                  (ListE (map (AppE (VarE 'someBrick) . VarE . fst) signatures))
              )
          )
          []
      masonsSig =
        SigD
          masonsFunctionName
          ( ForallT
              [PlainTV monadName SpecifiedSpec]
              []
              ( AppT
                  (AppT ArrowT (AppT (ConT masonsTypeName) (VarT monadName)))
                  (AppT (AppT (ConT ''Masons) (ConT tagName)) (VarT monadName))
              )
          )
      masonsDef =
        FunD
          masonsFunctionName
          [ Clause
              [VarP argumentName]
              ( NormalB
                  ( AppE
                      (VarE 'mkMasons)
                      ( ListE
                          ( map
                              ( \(brickName, _) ->
                                  TupE
                                    [ Just (AppE (VarE 'brickKey) (VarE brickName))
                                    , Just (AppE (VarE 'someMason) (AppE (VarE (fieldNameFor brickName)) (VarE argumentName)))
                                    ]
                              )
                              signatures
                          )
                      )
                  )
              )
              []
          ]
      instanceDec =
        InstanceD
          Nothing
          []
          (AppT (ConT ''IsRegistry) (ConT tagName))
          [ TySynInstD (TySynEqn Nothing (AppT (ConT ''MasonsOf) (ConT tagName)) (ConT masonsTypeName))
          , ValD (VarP 'registryOf) (NormalB (VarE registryName)) []
          , ValD (VarP 'masonsOf) (NormalB (VarE masonsFunctionName)) []
          ]
  pure [tagDec, masonsDec, registrySig, registryDec, masonsSig, masonsDef, instanceDec]

{- | Combine registries owned by different teams into one, with an 'IsRegistry' instance so composites nest.
Fails on an empty list, a registry listed twice, or a part with no 'IsRegistry' instance.
Brick keys must be unique across the composite; loading and 'Wall.Cli.wallMain' reject duplicates.

> composeRegistry "App" [''Accounts, ''Billing]

generates the tag @App@, the record @AppMasons m@ with one @masons@ followed by the part name field per part,
@appRegistry@, @appMasons@ and the instance.
-}
composeRegistry :: String -> [Name] -> Q [Dec]
composeRegistry catalogName parts = do
  when (null catalogName) $ fail "composeRegistry: empty catalog name"
  when (null parts) $ fail "composeRegistry: no registries listed"
  case find (\part -> length (filter (== part) parts) > 1) parts of
    Just repeated -> fail ("composeRegistry: " <> nameBase repeated <> " is listed more than once")
    Nothing -> pure ()
  for_ parts $ \part -> do
    instances <- reifyInstances ''IsRegistry [ConT part]
    when (null instances) $
      fail ("composeRegistry: " <> nameBase part <> " has no IsRegistry instance; derive it with deriveRegistry or composeRegistry")
  let tagName = mkName catalogName
      masonsTypeName = mkName (catalogName <> "Masons")
      registryName = mkName (lowerFirst catalogName <> "Registry")
      masonsFunctionName = mkName (lowerFirst catalogName <> "Masons")
      monadName = mkName "m"
      argumentName = mkName "masons"
      fieldNameFor part = mkName ("masons" <> nameBase part)
      noBang = Bang NoSourceUnpackedness NoSourceStrictness
      tagDec = DataD [] tagName [] Nothing [] []
      masonsDec =
        DataD
          []
          masonsTypeName
          [PlainTV monadName BndrReq]
          Nothing
          [ RecC
              masonsTypeName
              ( map
                  (\part -> (fieldNameFor part, noBang, AppT (AppT (ConT ''MasonsOf) (ConT part)) (VarT monadName)))
                  parts
              )
          ]
          []
      registrySig = SigD registryName (AppT (ConT ''Registry) (ConT tagName))
      registryDec =
        ValD
          (VarP registryName)
          ( NormalB
              ( AppE
                  (VarE 'combineRegistries)
                  ( ListE
                      ( map
                          (AppE (VarE 'retagRegistry) . AppTypeE (VarE 'registryOf) . ConT)
                          parts
                      )
                  )
              )
          )
          []
      masonsSig =
        SigD
          masonsFunctionName
          ( ForallT
              [PlainTV monadName SpecifiedSpec]
              []
              ( AppT
                  (AppT ArrowT (AppT (ConT masonsTypeName) (VarT monadName)))
                  (AppT (AppT (ConT ''Masons) (ConT tagName)) (VarT monadName))
              )
          )
      masonsDef =
        FunD
          masonsFunctionName
          [ Clause
              [VarP argumentName]
              ( NormalB
                  ( AppE
                      (VarE 'combineMasons)
                      ( ListE
                          ( map
                              ( \part ->
                                  AppE
                                    (VarE 'retagMasons)
                                    (AppE (AppTypeE (VarE 'masonsOf) (ConT part)) (AppE (VarE (fieldNameFor part)) (VarE argumentName)))
                              )
                              parts
                          )
                      )
                  )
              )
              []
          ]
      instanceDec =
        InstanceD
          Nothing
          []
          (AppT (ConT ''IsRegistry) (ConT tagName))
          [ TySynInstD (TySynEqn Nothing (AppT (ConT ''MasonsOf) (ConT tagName)) (ConT masonsTypeName))
          , ValD (VarP 'registryOf) (NormalB (VarE registryName)) []
          , ValD (VarP 'masonsOf) (NormalB (VarE masonsFunctionName)) []
          ]
  pure [tagDec, masonsDec, registrySig, registryDec, masonsSig, masonsDef, instanceDec]

brickSignature :: Name -> Q (Name, (Type, Type, Type))
brickSignature brickName = do
  info <- reify brickName
  case info of
    VarI _ signature _ -> case signature of
      AppT (AppT (AppT (ConT constructor) inputType) dependenciesType) outputType
        | constructor == ''Brick -> pure (brickName, (inputType, dependenciesType, outputType))
      _ ->
        fail
          ( "deriveRegistry: "
              <> nameBase brickName
              <> " needs a monomorphic signature of the form Brick input deps output"
          )
    _ -> fail ("deriveRegistry: " <> nameBase brickName <> " is not a value")

slotShape :: Type -> (SlotArity, Type)
slotShape = \case
  AppT ListT elementType -> (SlotMany, elementType)
  AppT (ConT listName) elementType | listName == ''[] -> (SlotMany, elementType)
  fieldType -> (SlotOne, fieldType)
