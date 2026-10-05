module Wall (
  -- * Bricks
  Brick (..),
  BrickKey (..),
  UniqueKey (..),
  Validation (..),
  valid,
  check,

  -- * Dependencies
  Deps,
  DepSpec (..),
  DepError (..),
  NodeId (..),
  NodeRef,
  noDeps,

  -- * For generated code; treat as internal
  Edge,
  mkDepsUnchecked,
  edgeOf,
  fieldAt,
  someRep,
  mkText,
  Proxy (..),

  -- * Walls
  MonadWall (..),
  Wall,
  wallTo,

  -- * Graph interpreter
  Blueprint (..),
  BlueprintNode (..),
  graphOf,

  -- * Template and fill
  Template (..),
  TemplateField (..),
  templateOf,
  templateShape,
  spliceFill,

  -- * Brick registry
  SomeBrick (..),
  BrickRegistry,
  emptyBricks,
  registerBrick,
  Catalog (..),
  CatalogEntry (..),
  catalogOf,
  typeName,
  inputSkeleton,

  -- * Loading specs
  LoadedNode (..),
  loadBlueprint,

  -- * CLI embedding
  wallMain,
) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.State.Strict (State, execState, get, gets, modify', put)
import Data.Aeson (FromJSON (..), Result (..), ToJSON (..), Value (..), eitherDecode, encode, fromJSON, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.TH (Options (..), defaultOptions, deriveJSON)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Char (toLower)
import Data.Dynamic (Dynamic, dynTypeRep, fromDynamic)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Typeable (Typeable)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Type.Reflection (SomeTypeRep (..), TypeRep, someTypeRepTyCon, tyConName, typeRep)

--------------------------------------------------------------------------------
-- Validation
--------------------------------------------------------------------------------

newtype Validation e a = Validation {getValidation :: Either e a}
  deriving stock (Functor, Show, Eq)

instance (Semigroup e) => Applicative (Validation e) where
  pure = Validation . Right
  Validation (Right f) <*> Validation (Right a) = Validation (Right (f a))
  Validation (Left es) <*> Validation (Left es') = Validation (Left (es <> es'))
  Validation (Left es) <*> _ = Validation (Left es)
  _ <*> Validation (Left es) = Validation (Left es)

valid :: Validation e ()
valid = Validation (Right ())

check :: Bool -> e -> Validation (NonEmpty e) ()
check True _ = valid
check False e = Validation (Left (e :| []))

failure :: e -> Validation (NonEmpty e) a
failure e = Validation (Left (e :| []))

validates :: Either e a -> Validation (NonEmpty e) a
validates = \case
  Left e -> failure e
  Right a -> pure a

--------------------------------------------------------------------------------
-- Brick
--------------------------------------------------------------------------------

newtype BrickKey = BrickKey {brickKeyText :: Text}
  deriving stock (Show, Eq, Ord)
  deriving newtype (ToJSON, FromJSON)

newtype UniqueKey = UniqueKey {uniqueKeyText :: Text}
  deriving stock (Show, Eq, Ord)

data Brick i d e c o = Brick
  { brickKey :: BrickKey
  , brickDescription :: Text
  , brickInputValidation :: i -> Validation (NonEmpty e) ()
  , brickValidation :: i -> d -> Validation (NonEmpty e) ()
  , brickUniqueBy :: i -> Maybe UniqueKey
  , brickCreate :: forall m. (Monad m) => c m -> i -> d -> m o
  }

--------------------------------------------------------------------------------
-- Dependencies
--------------------------------------------------------------------------------
newtype NodeId
  = NodeId {nodeIdText :: Text}
  deriving stock (Show, Eq, Ord)

newtype NodeRef a = NodeRef NodeId

data Edge = Edge {edgeTarget :: NodeId, edgeRep :: SomeTypeRep}
  deriving stock (Show, Eq)

newtype Deps d = Deps (Map Text Edge)

mkDepsUnchecked :: [(Text, Edge)] -> Deps d
mkDepsUnchecked = Deps . Map.fromList

edgeOf :: forall a. (Typeable a) => NodeRef a -> Edge
edgeOf (NodeRef n) = Edge n (SomeTypeRep (typeRep :: TypeRep a))

someRep :: forall a. (Typeable a) => Proxy a -> SomeTypeRep
someRep _ = SomeTypeRep (typeRep :: TypeRep a)

mkText :: String -> Text
mkText = T.pack

class DepSpec d where
  depFields :: Proxy d -> [(Text, SomeTypeRep)]
  buildDeps :: Map Text Dynamic -> Either DepError d

data DepError
  = MissingSlot Text
  | SlotTypeMismatch Text SomeTypeRep SomeTypeRep
  deriving stock (Show, Eq)

fieldAt :: forall a. (Typeable a) => Text -> Map Text Dynamic -> Either DepError a
fieldAt slot m = case Map.lookup slot m of
  Nothing -> Left (MissingSlot slot)
  Just dyn -> case fromDynamic dyn of
    Just a -> Right a
    Nothing -> Left (SlotTypeMismatch slot (SomeTypeRep (typeRep :: TypeRep a)) (dynTypeRep dyn))

noDeps :: Deps ()
noDeps = Deps Map.empty

instance DepSpec () where
  depFields _ = []
  buildDeps _ = Right ()

--------------------------------------------------------------------------------
-- Wall (tagless final)
--------------------------------------------------------------------------------

class (Monad m) => MonadWall m where
  lay :: (ToJSON i) => Brick i d e c o -> i -> Deps d -> m (NodeRef o)
  ensure :: (ToJSON i) => Brick i d e c o -> i -> Deps d -> m (NodeRef o)

newtype Wall a = Wall (forall m. (MonadWall m) => m a)

wallTo :: forall m a. (MonadWall m) => Wall a -> m a
wallTo (Wall ma) = ma

instance Functor Wall where
  fmap f (Wall ma) = Wall (fmap f ma)

instance Applicative Wall where
  pure a = Wall (pure a)
  Wall mf <*> Wall ma = Wall (mf <*> ma)

instance Monad Wall where
  Wall ma >>= k = Wall (ma >>= \a -> wallTo (k a))

instance MonadWall Wall where
  lay b inp ds = Wall (lay b inp ds)
  ensure b inp ds = Wall (ensure b inp ds)

--------------------------------------------------------------------------------
-- Graph interpreter
--------------------------------------------------------------------------------

data Blueprint = Blueprint
  { bpName :: Text
  , bpNodes :: [BlueprintNode]
  }
  deriving stock (Show, Eq)

data BlueprintNode = BlueprintNode
  { bnId :: Text
  , bnBrick :: BrickKey
  , bnInputs :: Value
  , bnDeps :: Map Text Text
  }
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions {fieldLabelModifier = \s -> case drop 2 s of { (c : cs) -> toLower c : cs; [] -> [] }, omitNothingFields = True} ''BlueprintNode)

$(deriveJSON defaultOptions {fieldLabelModifier = \s -> case drop 2 s of { (c : cs) -> toLower c : cs; [] -> [] }, omitNothingFields = True} ''Blueprint)

data GraphState = GraphState
  { gsNext :: !Int
  , gsNodes :: [BlueprintNode]
  , gsUniques :: Map (BrickKey, UniqueKey) NodeId
  }

newtype GraphM a = GraphM {runGraphM :: State GraphState a}
  deriving newtype (Functor, Applicative, Monad)

instance MonadWall GraphM where
  lay b inp ds = GraphM $ do
    st <- get
    let nid = NodeId ("n" <> mkText (show (gsNext st)))
        node =
          BlueprintNode
            { bnId = nodeIdText nid
            , bnBrick = brickKey b
            , bnInputs = toJSON inp
            , bnDeps = depsTargets ds
            }
    put st {gsNext = gsNext st + 1, gsNodes = node : gsNodes st}
    pure (NodeRef nid)
  ensure b inp ds = case brickUniqueBy b inp of
    Nothing -> lay b inp ds
    Just uk -> GraphM $ do
      let k = (brickKey b, uk)
      found <- gets (Map.lookup k . gsUniques)
      case found of
        Just nid -> pure (NodeRef nid)
        Nothing -> do
          NodeRef nid <- runGraphM (lay b inp ds)
          modify' \st -> st {gsUniques = Map.insert k nid (gsUniques st)}
          pure (NodeRef nid)

depsTargets :: Deps d -> Map Text Text
depsTargets (Deps m) = Map.map (nodeIdText . edgeTarget) m

graphOf :: Text -> Wall a -> Blueprint
graphOf name w =
  let st = execState (runGraphM (wallTo w)) (GraphState 0 [] Map.empty)
   in Blueprint {bpName = name, bpNodes = reverse (gsNodes st)}

--------------------------------------------------------------------------------
-- Template and fill
--------------------------------------------------------------------------------

data TemplateField = TemplateField
  { tfType :: Text
  , tfExample :: Maybe Value
  }
  deriving stock (Show, Eq)

data Template = Template
  { tmName :: Text
  , tmFields :: Map Text (Map Text TemplateField)
  }
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions {fieldLabelModifier = \s -> case drop 2 s of { (c : cs) -> toLower c : cs; [] -> [] }, omitNothingFields = True} ''TemplateField)

$(deriveJSON defaultOptions {fieldLabelModifier = \s -> case drop 2 s of { (c : cs) -> toLower c : cs; [] -> [] }, omitNothingFields = True} ''Template)

jsonKind :: Value -> Text
jsonKind = \case
  String _ -> "string"
  Number _ -> "number"
  Bool _ -> "boolean"
  Null -> "null"
  Array _ -> "array"
  Object _ -> "object"

valueToMap :: Value -> Map Text Value
valueToMap (Object o) = Map.fromList [(Key.toText k, v) | (k, v) <- KeyMap.toList o]
valueToMap _ = Map.empty

mapToValue :: Map Text Value -> Value
mapToValue = Object . KeyMap.fromList . map (first Key.fromText) . Map.toList

templateOf :: Blueprint -> Template
templateOf bp =
  Template
    { tmName = bpName bp
    , tmFields =
        Map.fromList
          [ ( bnId n
            , Map.map (\v -> TemplateField (jsonKind v) (Just v)) (valueToMap (bnInputs n))
            )
          | n <- bpNodes bp
          ]
    }

templateShape :: Template -> Map Text (Map Text Text)
templateShape tpl = Map.map (Map.map tfType) (tmFields tpl)

spliceFill :: Blueprint -> Value -> Either Text Blueprint
spliceFill bp filled = do
  fills <- asObject "fill file" filled
  let nodeIds = map bnId (bpNodes bp)
  for_ (Map.keys fills) \k ->
    unless (k `elem` nodeIds) $
      Left ("unknown node id in fill: " <> k)
  nodes' <- mapM (spliceNode fills) (bpNodes bp)
  pure bp {bpNodes = nodes'}
  where
    spliceNode fills n = case Map.lookup (bnId n) fills of
      Nothing -> Right n
      Just (Object fs) -> do
        let fieldMap = Map.fromList [(Key.toText k, v) | (k, v) <- KeyMap.toList fs]
            current = valueToMap (bnInputs n)
        for_ (Map.keys fieldMap) \k ->
          unless (Map.member k current) $
            Left ("node " <> bnId n <> ": unknown field " <> k)
        pure n {bnInputs = mapToValue (fieldMap `Map.union` current)}
      Just _ -> Left ("node " <> bnId n <> ": fill value must be a JSON object")

asObject :: Text -> Value -> Either Text (Map Text Value)
asObject what (Object o) = Right (Map.fromList [(Key.toText k, v) | (k, v) <- KeyMap.toList o])
asObject what _ = Left (what <> " must be a JSON object")

--------------------------------------------------------------------------------
-- Brick registry
--------------------------------------------------------------------------------

data SomeBrick
  = forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , DepSpec d
  ) =>
  SomeBrick
  { sbBrick :: Brick i d e c o
  , sbExampleInput :: Value
  , sbOutputRep :: SomeTypeRep
  }

type BrickRegistry = Map BrickKey SomeBrick

emptyBricks :: BrickRegistry
emptyBricks = Map.empty

registerBrick ::
  forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , DepSpec d
  ) =>
  Brick i d e c o -> i -> BrickRegistry -> BrickRegistry
registerBrick b ex reg = case Map.lookup key reg of
  Just _ ->
    error
      ( "registerBrick: duplicate brick key "
          <> T.unpack (brickKeyText key)
      )
  Nothing ->
    Map.insert key (SomeBrick b (toJSON ex) (SomeTypeRep (typeRep :: TypeRep o))) reg
  where
    key = brickKey b

brickDepFields :: forall d i e c o. (DepSpec d) => Brick i d e c o -> [(Text, SomeTypeRep)]
brickDepFields _ = depFields (Proxy @d)

typeName :: SomeTypeRep -> Text
typeName r = mkText (tyConName (someTypeRepTyCon r))

inputSkeleton :: Value -> Value
inputSkeleton ex =
  mapToValue . Map.map (\v -> object ["type" .= jsonKind v, "example" .= v]) $ valueToMap ex

data CatalogEntry = CatalogEntry
  { ceKey :: BrickKey
  , ceDescription :: Text
  , ceInput :: Value
  , ceDeps :: Map Text Text
  , ceOutput :: Text
  }
  deriving stock (Show, Eq)

newtype Catalog = Catalog
  { ctBricks :: [CatalogEntry]
  }
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions {fieldLabelModifier = \s -> case drop 2 s of { (c : cs) -> toLower c : cs; [] -> [] }, omitNothingFields = True} ''CatalogEntry)

$(deriveJSON defaultOptions {fieldLabelModifier = \s -> case drop 2 s of { (c : cs) -> toLower c : cs; [] -> [] }, omitNothingFields = True} ''Catalog)

catalogOf :: BrickRegistry -> Catalog
catalogOf reg = Catalog {ctBricks = map entry (Map.toList reg)}
  where
    entry :: (BrickKey, SomeBrick) -> CatalogEntry
    entry (_, SomeBrick b ex outRep) =
      CatalogEntry
        { ceKey = brickKey b
        , ceDescription = brickDescription b
        , ceInput = inputSkeleton ex
        , ceDeps = Map.fromList [(slot, typeName rep) | (slot, rep) <- brickDepFields b]
        , ceOutput = typeName outRep
        }

--------------------------------------------------------------------------------
-- Loading specs
--------------------------------------------------------------------------------

data LoadedNode
  = forall i d e c o.
  ( Typeable i
  , Typeable o
  , ToJSON i
  , FromJSON i
  , DepSpec d
  ) =>
  LoadedNode
  { lnId :: Text
  , lnBrick :: Brick i d e c o
  , lnInput :: i
  , lnDeps :: Map Text NodeId
  }

loadBlueprint :: BrickRegistry -> Value -> Either (NonEmpty Text) [LoadedNode]
loadBlueprint reg v = case fromJSON v of
  Error err -> Left ("invalid blueprint: " <> mkText err :| [])
  Success bp -> getValidation (validateBlueprint reg bp)

validateBlueprint :: BrickRegistry -> Blueprint -> Validation (NonEmpty Text) [LoadedNode]
validateBlueprint reg bp =
  traverse (checkNode reg outputReps positions) (zip [0 :: Int ..] (bpNodes bp))
  where
    outputReps =
      Map.fromList
        [ (bnId n, sbOutputRep sb)
        | n <- bpNodes bp
        , Just sb <- [Map.lookup (bnBrick n) reg]
        ]
    positions = Map.fromList (zip (map bnId (bpNodes bp)) [0 :: Int ..])

checkNode ::
  BrickRegistry ->
  Map Text SomeTypeRep ->
  Map Text Int ->
  (Int, BlueprintNode) ->
  Validation (NonEmpty Text) LoadedNode
checkNode reg outputReps positions (idx, n) = case Map.lookup (bnBrick n) reg of
  Nothing -> failure ("node " <> bnId n <> ": unknown brick " <> brickKeyText (bnBrick n))
  Just (SomeBrick b _ex _rep) ->
    let inp = validates $ case fromJSON (bnInputs n) of
          Error err -> Left ("node " <> bnId n <> ": invalid inputs: " <> mkText err)
          Success i -> Right i
        expected = Map.fromList (brickDepFields b)
        provided = bnDeps n
        missing = [s | s <- Map.keys expected, not (Map.member s provided)]
        missingErrs = for_ missing \s -> failure (bnId n <> " deps." <> s <> ": missing")
        wired = Map.traverseWithKey (checkEdge idx (bnId n) expected outputReps positions) provided
     in (\i () w -> LoadedNode {lnId = bnId n, lnBrick = b, lnInput = i, lnDeps = w})
          <$> inp
          <*> missingErrs
          <*> wired
  where
    checkEdge idx nodeId expected outputReps positions slot target =
      NodeId target <$ (checkSlot *> checkOrder *> checkType)
      where
        checkSlot = case Map.lookup slot expected of
          Nothing ->
            failure
              ( nodeId
                  <> " deps."
                  <> slot
                  <> ": unknown slot (valid: "
                  <> T.intercalate ", " (Map.keys expected)
                  <> ")"
              )
          Just r -> pure r
        checkOrder = case Map.lookup target positions of
          Nothing -> failure (nodeId <> " deps." <> slot <> ": unknown node " <> target)
          Just pos ->
            if pos >= idx
              then
                failure
                  ( nodeId
                      <> " deps."
                      <> slot
                      <> ": must reference an earlier node, "
                      <> target
                      <> " comes later"
                  )
              else valid
        checkType
          | Just pos <- Map.lookup target positions
          , pos < idx =
              case (Map.lookup slot expected, Map.lookup target outputReps) of
                (Just wantRep, Just actualRep) ->
                  if wantRep /= actualRep
                    then
                      failure
                        ( nodeId
                            <> " deps."
                            <> slot
                            <> ": expected "
                            <> typeName wantRep
                            <> ", node "
                            <> target
                            <> " produces "
                            <> typeName actualRep
                        )
                    else valid
                _ -> valid
          | otherwise = valid

--------------------------------------------------------------------------------
-- CLI embedding
--------------------------------------------------------------------------------

wallMain :: BrickRegistry -> IO ()
wallMain reg =
  getArgs >>= \case
    ["catalog"] -> BLC.putStrLn (encode (catalogOf reg))
    ["graph", file] -> withBlueprint file (BLC.putStrLn . encode)
    ["template", file] -> withBlueprint file \v ->
      case fromJSON v :: Result Blueprint of
        Error err -> do
          hPutStrLn stderr ("invalid blueprint: " ++ err)
          exitFailure
        Success bp -> BLC.putStrLn (encode (templateOf bp))
    ["splice", file, filledFile] -> withBlueprint file \v ->
      case fromJSON v :: Result Blueprint of
        Error err -> do
          hPutStrLn stderr ("invalid blueprint: " ++ err)
          exitFailure
        Success bp -> do
          filledRaw <- BL.readFile filledFile
          case eitherDecode filledRaw :: Either String Value of
            Left err -> do
              hPutStrLn stderr ("invalid fill file: " ++ err)
              exitFailure
            Right filled -> case spliceFill bp filled of
              Left err -> do
                TIO.hPutStrLn stderr err
                exitFailure
              Right bp' -> BLC.putStrLn (encode bp')
    ["lint", file] -> withBlueprint file \bp ->
      case loadBlueprint reg bp of
        Left errs -> do
          for_ errs (TIO.hPutStrLn stderr)
          exitFailure
        Right _nodes -> putStrLn "ok"
    _ -> do
      hPutStrLn
        stderr
        ( "usage: wall catalog | graph FILE.wall | template FILE.wall | "
            <> "splice FILE.wall FILLED.json | lint FILE.wall"
        )
      exitFailure
  where
    withBlueprint :: FilePath -> (Value -> IO ()) -> IO ()
    withBlueprint file k = do
      raw <- BL.readFile file
      case eitherDecode raw of
        Left err -> do
          hPutStrLn stderr ("invalid blueprint: " ++ err)
          exitFailure
        Right v -> k v
