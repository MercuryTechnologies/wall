{-# LANGUAGE RoleAnnotations #-}

{- HLINT ignore "Avoid lambda using `infix`" -}

-- | The graphula monad and the operations that generate and insert entities.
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
import Wall.Graphula.Entity (EntityCapabilities (..), Keyed (..), SqlEntity)
import Wall.Graphula.Failure
import Wall.Graphula.Node (entityName, keyedNodeBrick, nodeBrick)
import Wall.Graphula.Options

-- | Settings for a run.
data GraphulaConfig = GraphulaConfig
  { graphulaName :: Text
  -- ^ Name of the resulting plan.
  , graphulaSeed :: Int
  -- ^ Seed for input generation; the same seed gives the same run.
  , graphulaMaxConstrainAttempts :: Int
  -- ^ Inputs to try per insert attempt before failing a constraint.
  , graphulaMaxInsertAttempts :: Int
  -- ^ Insert attempts per node before failing.
  , graphulaIdempotent :: Bool
  -- ^ Make a repeated 'node' reuse an existing entity, shown in the plan as a shared brick id.
  }
  deriving stock (Show, Eq)

-- | Default settings (100 attempts each, not idempotent) from a plan name and seed.
graphulaConfig :: Text -> Int -> GraphulaConfig
graphulaConfig name seed =
  GraphulaConfig
    { graphulaName = name
    , graphulaSeed = seed
    , graphulaMaxConstrainAttempts = 100
    , graphulaMaxInsertAttempts = 100
    , graphulaIdempotent = False
    }

-- | The result of a run.
data GraphulaRun t = GraphulaRun
  { graphulaOutcome :: Either GenerationFailure t
  -- ^ The typed outputs, or the failure.
  , graphulaPlan :: Plan
  -- ^ The committed bricks as plan data.
  , graphulaLayout :: Maybe (Layout t)
  -- ^ A layout that replays the plan; absent on failure.
  , graphulaLog :: RunLog
  -- ^ What each committed brick received and produced.
  }

-- | An inserted entity, scoped to the program that placed it.
data Placed s a = Placed
  { placedReference :: BrickReference s (Key a)
  -- ^ Reference for use as a dependency of later nodes.
  , placedEntity :: Entity a
  }

unscope :: Placed s a -> Placed Unscoped a
unscope Placed {placedReference, placedEntity} = Placed (unsafeReference (referenceId placedReference)) placedEntity

rescope :: Placed Unscoped a -> Placed s a
rescope Placed {placedReference, placedEntity} = Placed (unsafeReference (referenceId placedReference)) placedEntity

-- | The real key of a placed entity.
placedKey :: (PersistEntity a) => Placed s a -> Key a
placedKey = entityKey . placedEntity

-- | Return the real key of a placed entity.
placedOutput :: (SqlEntity a) => Placed s a -> Outputs s (Key a)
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

-- | A program that generates and inserts entities in @m@; the scope @s@ keeps a reference from being used in another program.
newtype GraphulaT s m a
  = GraphulaT (ReaderT (GraphulaEnvironment m) (ExceptT GenerationFailure (StateT GraphulaState m)) a)
  deriving newtype (Functor, Applicative, Monad, MonadIO)

type role GraphulaT nominal nominal nominal

-- | Run a program; its outputs must be polymorphic in the scope.
runGraphulaT ::
  (Monad m) =>
  GraphulaConfig ->
  EntityCapabilities m ->
  (forall s. GraphulaT s m (Outputs s t)) ->
  m (GraphulaRun t)
runGraphulaT config capabilities action = runUnscoped config capabilities (action @Unscoped)

runUnscoped ::
  (Monad m) =>
  GraphulaConfig ->
  EntityCapabilities m ->
  GraphulaT Unscoped m (Outputs Unscoped t) ->
  m (GraphulaRun t)
runUnscoped config capabilities (GraphulaT action) = do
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
      outcome = generated >>= \outputs -> first GenerationFailureOutputs (readOutputs outputs found)
      plan =
        Plan
          { planName = graphulaName config
          , planLaid = reverse (stateLaid final)
          }
      producedOutputs = either (const Nothing) Just generated
  pure
    GraphulaRun
      { graphulaOutcome = outcome
      , graphulaPlan = plan
      , graphulaLayout = Layout plan <$> producedOutputs
      , graphulaLog =
          RunLog
            { runLogPlan = graphulaName config
            , runLogRecords = reverse (stateRecords final)
            , runLogFailure = Nothing
            }
      }

liftState :: (Monad m) => StateT GraphulaState m a -> GraphulaT s m a
liftState = GraphulaT . lift . lift

liftBase :: (Monad m) => m a -> GraphulaT s m a
liftBase = GraphulaT . lift . lift . lift

failWith :: (Monad m) => GenerationFailure -> GraphulaT s m a
failWith = GraphulaT . lift . throwE

environment :: (Monad m) => GraphulaT s m (GraphulaEnvironment m)
environment = GraphulaT ask

generationSize :: Int
generationSize = 5

generate :: (Monad m, Arbitrary i) => GraphulaT s m i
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
  forall a d s m.
  (SqlEntity a, HasDependencies d, Monad m) =>
  Dependencies d ->
  GraphulaT s m d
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
  forall a i j d s m.
  (SqlEntity a, Arbitrary i, ToJSON j, HasDependencies d, Monad m) =>
  Brick j d (Key a) ->
  (EntityCapabilities m -> a -> m (Either Text (Key a))) ->
  (d -> i -> a) ->
  (i -> j) ->
  Bool ->
  Dependencies d ->
  NodeOptions i ->
  GraphulaT s m (Placed s a)
place definition insert build wrap dedupe dependencies options = do
  GraphulaEnvironment {environmentConfig, environmentCapabilities} <- environment
  resolved <- resolve @a dependencies
  let constrained :: Int -> GraphulaT s m i
      constrained remaining
        | remaining <= 0 = failWith (GenerationFailureMaxAttemptsToConstrain representation)
        | otherwise =
            generate >>= \candidate ->
              maybe (constrained (remaining - 1)) pure (applyOptions options candidate)

      attempt :: Int -> GraphulaT s m (Placed s a)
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
                liftBase (insert environmentCapabilities record) >>= \case
                  Left _ -> attempt (remaining - 1)
                  Right key -> commit input record key
  attempt (graphulaMaxInsertAttempts environmentConfig)
  where
    representation = typeRep (Proxy @a)

    findSeen record = liftState $ do
      seen <- gets stateSeen
      pure (rescope <$> (asum (map (`Map.lookup` seen) (uniqueTexts record)) >>= fromDynamic))

    commit :: j -> a -> Key a -> GraphulaT s m (Placed s a)
    commit input record key = liftState $ do
      state <- get
      let identifier = "b" <> T.pack (show (stateNext state))
          placed = Placed (unsafeReference (BrickId identifier)) (Entity key record)
          encoded = toJSON input :: Value
          laid =
            Laid
              { laidId = identifier
              , laidBrick = brickKey definition
              , laidInputs = encoded
              , laidDependencies = mortarTargets dependencies
              }
          logged =
            RunRecord
              { recordId = identifier
              , recordBrick = brickKey definition
              , recordInput = encoded
              , recordOutput = toJSON key
              }
          seen =
            if dedupe
              then foldr (\text -> Map.insert text (toDyn (unscope placed))) (stateSeen state) (uniqueTexts record)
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

-- | Generate an input, apply the options, insert, and retry with a fresh input when the insert fails. Only the committed brick is recorded.
node ::
  forall a i d s m.
  (SqlEntity a, Arbitrary i, ToJSON i, HasDependencies d, Monad m) =>
  (d -> i -> a) ->
  References d s ->
  NodeOptions i ->
  GraphulaT s m (Placed s a)
node build references =
  place (nodeBrick build) insertEntity build id True (toDependencies @d @s references)

-- | Like 'node', inserting under the given key.
nodeKeyed ::
  forall a i d s m.
  (SqlEntity a, Arbitrary i, ToJSON i, HasDependencies d, Monad m) =>
  (d -> i -> a) ->
  Key a ->
  References d s ->
  NodeOptions i ->
  GraphulaT s m (Placed s a)
nodeKeyed build key references =
  place
    (keyedNodeBrick build)
    (\capabilities -> insertKeyedEntity capabilities key)
    build
    (Keyed key)
    False
    (toDependencies @d @s references)
