module Wall.Graphula.Monad (
  GraphulaT,
  GraphulaConfig (..),
  graphulaConfig,
  GraphulaRun (..),
  runGraphulaT,
  Placed (..),
  placedKey,
  placedOutput,
  node,
  nodeKeyed,
) where

import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.State.Strict (StateT, get, gets, put, runStateT)
import Data.Aeson (ToJSON (..), Value)
import Data.Bifunctor (first)
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.Foldable (asum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (Proxy (..), typeRep)
import Database.Persist (Entity (..), Key, PersistEntity (..))
import Test.QuickCheck (Arbitrary (..), choose)
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (QCGen, mkQCGen)
import Wall
import Wall.Graphula.Entity (EntityCapabilities, Keyed (..), SqlEntity)
import Wall.Graphula.Failure
import Wall.Graphula.Node (entityName, keyedNodeBrick, nodeBrick)
import Wall.Graphula.Options

data GraphulaConfig = GraphulaConfig
  { graphulaName :: Text
  , graphulaSeed :: Int
  , graphulaMaxConstrainAttempts :: Int
  , graphulaMaxInsertAttempts :: Int
  , graphulaIdempotent :: Bool
  }
  deriving stock (Show, Eq)

graphulaConfig :: Text -> Int -> GraphulaConfig
graphulaConfig name seed =
  GraphulaConfig
    { graphulaName = name
    , graphulaSeed = seed
    , graphulaMaxConstrainAttempts = 100
    , graphulaMaxInsertAttempts = 100
    , graphulaIdempotent = False
    }

data GraphulaRun t = GraphulaRun
  { graphulaOutcome :: Either GenerationFailure t
  , graphulaPlan :: Plan
  , graphulaLayout :: Maybe (Layout t)
  , graphulaLog :: RunLog
  }

data Placed a = Placed
  { placedReference :: BrickReference (Key a)
  , placedEntity :: Entity a
  }

placedKey :: (PersistEntity a) => Placed a -> Key a
placedKey = entityKey . placedEntity

placedOutput :: (SqlEntity a) => Placed a -> Outputs (Key a)
placedOutput = output . placedReference

data GraphulaEnvironment m = GraphulaEnvironment
  { environmentConfig :: GraphulaConfig
  , environmentCapabilities :: EntityCapabilities m
  }

data GraphulaState = GraphulaState
  { stateGen :: QCGen
  , stateNext :: !Int
  , stateOutputs :: Map Text Dynamic
  , stateLaid :: [Laid]
  , stateRecords :: [RunRecord]
  , stateSeen :: Map Text Dynamic
  }

newtype GraphulaT m a
  = GraphulaT (ReaderT (GraphulaEnvironment m) (ExceptT GenerationFailure (StateT GraphulaState m)) a)
  deriving newtype (Functor, Applicative, Monad, MonadIO)

runGraphulaT ::
  (Monad m) =>
  GraphulaConfig ->
  EntityCapabilities m ->
  GraphulaT m (Outputs t) ->
  m (GraphulaRun t)
runGraphulaT config capabilities (GraphulaT action) = do
  (generated, final) <-
    runStateT
      (runExceptT (runReaderT action (GraphulaEnvironment config capabilities)))
      GraphulaState
        { stateGen = mkQCGen (graphulaSeed config)
        , stateNext = 0
        , stateOutputs = Map.empty
        , stateLaid = []
        , stateRecords = []
        , stateSeen = Map.empty
        }
  let found = Map.mapKeys BrickId (stateOutputs final)
      outcome = generated >>= first GenerationFailureOutputs . readOutputs' found
      plan outputs =
        Plan
          { planName = graphulaName config
          , planLaid = reverse (stateLaid final)
          , planRoots = maybe [] (map fst . outputsRoots) outputs
          }
      producedOutputs = either (const Nothing) Just generated
  pure
    GraphulaRun
      { graphulaOutcome = outcome
      , graphulaPlan = plan producedOutputs
      , graphulaLayout = (\outputs -> Layout (plan (Just outputs)) outputs) <$> producedOutputs
      , graphulaLog =
          RunLog
            { runLogPlan = graphulaName config
            , runLogRecords = reverse (stateRecords final)
            , runLogFailure = Nothing
            }
      }
  where
    readOutputs' found outputs = readOutputs outputs found

liftState :: (Monad m) => StateT GraphulaState m a -> GraphulaT m a
liftState = GraphulaT . lift . lift

liftBase :: (Monad m) => m a -> GraphulaT m a
liftBase = GraphulaT . lift . lift . lift

failWith :: (Monad m) => GenerationFailure -> GraphulaT m a
failWith = GraphulaT . lift . throwE

environment :: (Monad m) => GraphulaT m (GraphulaEnvironment m)
environment = GraphulaT ask

generationSize :: Int
generationSize = 5

generate :: (Monad m, Arbitrary i) => GraphulaT m i
generate = liftState $ do
  state <- get
  let (input, next) = unGen ((,) <$> arbitrary <*> choose (minBound, maxBound)) (stateGen state) generationSize
  put state {stateGen = mkQCGen next}
  pure input

uniqueTexts :: forall a. (PersistEntity a) => a -> [Text]
uniqueTexts record =
  zipWith
    (\index unique -> entityName @a <> "#" <> T.pack (show index) <> T.pack (show (persistUniqueToValues unique)))
    [0 :: Int ..]
    (persistUniqueKeys record)

resolve ::
  forall a d m.
  (SqlEntity a, HasDependencies d, Monad m) =>
  Dependencies d ->
  GraphulaT m d
resolve dependencies = do
  outputs <- liftState (gets stateOutputs)
  let found =
        Map.traverseWithKey
          ( \slot ->
              traverse (maybe (Left (MissingSlot slot)) Right . (`Map.lookup` outputs))
          )
          (mortarTargets dependencies)
  case found >>= buildDependencies of
    Left problem -> failWith (GenerationFailureDependencies (typeRep (Proxy @a)) problem)
    Right resolved -> pure resolved

place ::
  forall a i j d m.
  (SqlEntity a, Arbitrary i, ToJSON j, HasDependencies d, Monad m) =>
  Brick j d Text EntityCapabilities (Key a) ->
  (d -> i -> a) ->
  (i -> j) ->
  Bool ->
  Dependencies d ->
  NodeOptions i ->
  GraphulaT m (Placed a)
place brick build wrap dedupe dependencies options = do
  GraphulaEnvironment {environmentConfig, environmentCapabilities} <- environment
  resolved <- resolve @a dependencies
  let constrained :: Int -> GraphulaT m i
      constrained remaining
        | remaining <= 0 = failWith (GenerationFailureMaxAttemptsToConstrain representation)
        | otherwise =
            generate >>= \candidate ->
              maybe (constrained (remaining - 1)) pure (applyOptions options candidate)

      attempt :: Int -> GraphulaT m (Placed a)
      attempt remaining
        | remaining <= 0 = failWith (GenerationFailureMaxAttemptsToInsert representation)
        | otherwise = do
            raw <- constrained (graphulaMaxConstrainAttempts environmentConfig)
            let input = wrap raw
                record = build resolved raw
            existing <-
              if dedupe && graphulaIdempotent environmentConfig
                then findSeen record
                else pure Nothing
            case existing of
              Just placed -> pure placed
              Nothing ->
                liftBase (brickBuild brick environmentCapabilities input resolved) >>= \case
                  Left _ -> attempt (remaining - 1)
                  Right key -> commit input record key
  attempt (graphulaMaxInsertAttempts environmentConfig)
  where
    representation = typeRep (Proxy @a)

    findSeen record = liftState $ do
      seen <- gets stateSeen
      pure (asum (map (`Map.lookup` seen) (uniqueTexts record)) >>= fromDynamic)

    commit :: j -> a -> Key a -> GraphulaT m (Placed a)
    commit input record key = liftState $ do
      state <- get
      let identifier = "b" <> T.pack (show (stateNext state))
          placed = Placed (BrickReference (BrickId identifier)) (Entity key record)
          encoded = toJSON input :: Value
          laid =
            Laid
              { laidId = identifier
              , laidBrick = brickKey brick
              , laidInputs = encoded
              , laidDependencies = mortarTargets dependencies
              }
          logged =
            RunRecord
              { recordId = identifier
              , recordBrick = brickKey brick
              , recordInput = encoded
              , recordOutput = toJSON key
              }
          seen =
            if dedupe
              then foldr (\text -> Map.insert text (toDyn placed)) (stateSeen state) (uniqueTexts record)
              else stateSeen state
      put
        state
          { stateNext = stateNext state + 1
          , stateOutputs = Map.insert identifier (toDyn key) (stateOutputs state)
          , stateLaid = laid : stateLaid state
          , stateRecords = logged : stateRecords state
          , stateSeen = seen
          }
      pure placed

node ::
  forall a i d m.
  (SqlEntity a, Arbitrary i, ToJSON i, HasDependencies d, Monad m) =>
  (d -> i -> a) ->
  PositionalReference d ->
  NodeOptions i ->
  GraphulaT m (Placed a)
node build references = place (nodeBrick build) build id True (positionalDependencies @d references)

nodeKeyed ::
  forall a i d m.
  (SqlEntity a, Arbitrary i, ToJSON i, HasDependencies d, Monad m) =>
  (d -> i -> a) ->
  Key a ->
  PositionalReference d ->
  NodeOptions i ->
  GraphulaT m (Placed a)
nodeKeyed build key references = place (keyedNodeBrick build) build (Keyed key) False (positionalDependencies @d references)
