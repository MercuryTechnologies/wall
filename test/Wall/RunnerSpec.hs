module Wall.RunnerSpec (spec) where

import Control.Monad (forM_, replicateM_, void)
import Control.Monad.Trans.State.Strict (State, modify, runState)
import Data.Aeson (Value (Array), eitherDecode, encode, toJSON)
import Data.IORef (newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Test.Hspec

import Wall
import Wall.Fixture
import Wall.Fixture.Billing qualified as Billing

spec :: Spec
spec = do
  let runWall laids = do
        world <- newIORef emptyWorld
        let plan = (planOf "the-wall" seedPost) {planLaid = laids}
        case loadPlan exampleBricks plan of
          Left errors -> fail (show errors)
          Right loaded -> do
            outcome <- runLoaded (fixtureCapabilities world) loaded
            pure (world, outcome)
  describe "runLoaded" $ do
    it "outside the wall: runs the seed-post graph end to end" $ do
      (world, outcome) <- runWall (planLaid (planOf "the-wall" seedPost))
      runFailure outcome `shouldBe` Nothing
      runCommitted outcome
        `shouldBe` Map.fromList
          [ (BrickId "b0", toJSON (UserOutput (UserId "u0")))
          , (BrickId "b1", toJSON (UserOutput (UserId "u1")))
          , (BrickId "b2", toJSON (TeamOutput (TeamId "t0")))
          , (BrickId "b3", toJSON (PostOutput (PostId "p0")))
          ]
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldTeams finalWorld) `shouldBe` 1
      length (worldPosts finalWorld) `shouldBe` 1

    it "encodes no error constructor as an empty array" $
      forM_ [minBound .. maxBound :: PostError] $ \e ->
        toJSON e `shouldNotBe` Array mempty

    it "echoes: every laid brick reaches its capabilities, so a repeated lay hits the duplicate check" $ do
      let repeated = planOf "repeated" $ do
            seeded <- seedTeam
            _ <- welcome seeded
            lay
              post
              (PostInput "Another Brick in the Wall, Part II" "We don't need no education")
              (seededAdmin seeded, seededTeam seeded)
      length (planLaid repeated) `shouldBe` 5
      (world, outcome) <- runWall (planLaid repeated)
      failure <-
        case runFailure outcome of
          Just found -> pure found
          Nothing -> fail "expected a failure"
      failure
        `shouldBe` RunError
          "b4"
          (BrickKey "post")
          (RunCauseBrick (toJSON DuplicatePost))
      Map.keys (runCommitted outcome) `shouldBe` map BrickId ["b0", "b1", "b2", "b3"]
      encode failure `shouldSatisfy` \bytes ->
        T.isInfixOf "DuplicatePost" (TL.toStrict (TLE.decodeUtf8 bytes))
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldPosts finalWorld) `shouldBe` 1

    it "the wall: the runner rejects an invalid input handed to it directly" $ do
      let loaded =
            Loaded
              { loadedId = "solo"
              , loadedBrick = user
              , loadedInput = UserInput "Nick Mason" "not-an-email"
              , loadedDependencies = Map.empty :: Map.Map Text (Bond BrickId)
              , loadedCapability = fixtureUsers
              }
      world <- newIORef emptyWorld
      outcome <- runLoaded (fixtureCapabilities world) [loaded]
      runFailure outcome
        `shouldBe` Just
          ( RunError
              "solo"
              (BrickKey "user")
              (RunCauseValidation (toJSON (InvalidEmail "not-an-email") :| []))
          )

    it "don't leave me now: passing a reference twice creates one user" $ do
      let shared = planOf "shared" $ do
            admin <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            member <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") ()
            seeded <- lay team (TeamInput "Pink Floyd") (admin, member)
            lay post (PostInput "Echoes" "Overhead the albatross") (admin, seeded)
      map laidId (planLaid shared) `shouldBe` ["b0", "b1", "b2", "b3"]
      (world, outcome) <- runWall (planLaid shared)
      runFailure outcome `shouldBe` Nothing
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldPosts finalWorld) `shouldBe` 1

    it "set the controls: a Haskell-authored fan-in hands every member to the band" $ do
      (world, outcome) <- runWall (planLaid (planOf "set-the-controls" seedBand))
      runFailure outcome `shouldBe` Nothing
      finalWorld <- readIORef world
      worldBands finalWorld
        `shouldBe` [(BandInput "Pink Floyd", map UserId ["u1", "u2", "u3", "u4"])]

    it "wish you were here: a JSON-authored fan-in runs the same as the Haskell one" $ do
      world <- newIORef emptyWorld
      plan <- either fail pure (eitherDecode seedBandJson)
      report <- runPlan exampleBricks (fixtureCapabilities world) plan noOutput
      case report of
        Left failure -> expectationFailure (show failure)
        Right ((), RunReport {reportLog}) -> do
          runLogFailure reportLog `shouldBe` Nothing
          map recordId (runLogRecords reportLog)
            `shouldBe` ["steve", "syd", "roger", "rick", "nick", "floyd"]
      finalWorld <- readIORef world
      worldBands finalWorld
        `shouldBe` [(BandInput "Pink Floyd", map UserId ["u1", "u2", "u3", "u4"])]

    it "an empty list slot loads, and the brick's own validation decides" $ do
      let solo = planOf "solo" $ do
            manager <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            lay band (BandInput "Pink Floyd") (manager, [])
      (world, outcome) <- runWall (planLaid solo)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "band") (RunCauseBrick (toJSON BandHasNoMembers)))
      finalWorld <- readIORef world
      worldBands finalWorld `shouldBe` []

    it "the runner flags distinct ids whose dependency outputs are identical as a duplicate unique key" $ do
      let aliased = planOf "aliased" $ do
            first <- lay Billing.billingUser (Billing.BillingUserInput "pro") ()
            second <- lay Billing.billingUser (Billing.BillingUserInput "pro") ()
            _ <- lay Billing.invoice (Billing.InvoiceInput 10) first
            _ <- lay Billing.invoice (Billing.InvoiceInput 10) second
            pure ()
      report <- runPlan Billing.collidingBricks Billing.collidingCapabilities aliased noOutput
      case report of
        Right _ -> expectationFailure "expected a brick failure"
        Left (RunBricksFailed RunReport {reportLog}) -> do
          runLogFailure reportLog
            `shouldBe` Just (RunError "b3" (BrickKey "invoice") (RunCauseDuplicateUnique "b2"))
          map recordId (runLogRecords reportLog) `shouldBe` ["b0", "b1", "b2"]
        Left other -> expectationFailure (show other)

    it "the runner allows identical inputs when the dependency outputs differ" $ do
      let distinct = planOf "distinct" $ do
            first <- lay Billing.billingUser (Billing.BillingUserInput "pro") ()
            second <- lay Billing.billingUser (Billing.BillingUserInput "free") ()
            _ <- lay Billing.invoice (Billing.InvoiceInput 10) first
            _ <- lay Billing.invoice (Billing.InvoiceInput 10) second
            pure ()
      report <- runPlan Billing.collidingBricks Billing.collidingCapabilities distinct noOutput
      case report of
        Left failure -> expectationFailure (show failure)
        Right ((), RunReport {reportLog}) -> runLogFailure reportLog `shouldBe` Nothing

    it "the thin ice: a brick can refuse before any capabilities mutation" $ do
      let solo = planOf "solo" $ do
            only <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            _ <- lay team (TeamInput "One Man Band") (only, only)
            pure ()
      (world, outcome) <- runWall (planLaid solo)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "team") (RunCauseBrick (toJSON TeamNeedsTwoPeople)))
      Map.keys (runCommitted outcome) `shouldBe` [BrickId "b0"]
      finalWorld <- readIORef world
      worldTeams finalWorld `shouldBe` []

    it "reuses existing users when the same layout runs twice against one world" $ do
      world <- newIORef emptyWorld
      let plan = planOf "the-wall" seedPost
          runOnce = runPlan exampleBricks (fixtureCapabilities world) plan noOutput
      first <- runOnce
      second <- runOnce
      case (first, second) of
        (Right ((), firstReport), Left (RunBricksFailed secondReport)) -> do
          runLogFailure (reportLog firstReport) `shouldBe` Nothing
          runLogFailure (reportLog secondReport) `shouldBe` Just (RunError "b3" (BrickKey "post") (RunCauseBrick (toJSON DuplicatePost)))
          map recordOutput (take 2 (runLogRecords (reportLog secondReport)))
            `shouldBe` map recordOutput (take 2 (runLogRecords (reportLog firstReport)))
        _ -> expectationFailure "expected both runs to load"
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2

    it "fails when the email is taken by a different user" $ do
      world <- newIORef emptyWorld
      let runUser name =
            runPlan
              exampleBricks
              (fixtureCapabilities world)
              (planOf "one" (lay user (UserInput name "syd@pinkfloyd.test") ()))
              noOutput
      _ <- runUser "Syd Barrett"
      second <- runUser "Roger Waters"
      case second of
        Left (RunBricksFailed report) ->
          runLogFailure (reportLog report)
            `shouldBe` Just (RunError "b0" (BrickKey "user") (RunCauseBrick (toJSON (DuplicateEmail "syd@pinkfloyd.test"))))
        other -> expectationFailure (show (void other))

  describe "environment" $ do
    it "runs in a pure monad" $ do
      let plan = planOf "pure" (lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ())
          (report, notes) =
            runState
              (runPlan splitBricks splitEnvironment plan noOutput)
              []
      case report of
        Left failure -> expectationFailure (show failure)
        Right ((), RunReport {reportLog}) -> runLogFailure reportLog `shouldBe` Nothing
      notes `shouldBe` ["member:syd@pinkfloyd.test"]

    it "gives two bricks of one capability type separate implementations" $ do
      let plan = planOf "split" $ do
            _ <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            lay adminUser (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
          (report, notes) =
            runState
              (runPlan splitBricks splitEnvironment plan noOutput)
              []
      case report of
        Left failure -> expectationFailure (show failure)
        Right ((), RunReport {reportLog}) -> runLogFailure reportLog `shouldBe` Nothing
      notes `shouldBe` ["member:syd@pinkfloyd.test", "admin:roger@pinkfloyd.test"]

data SplitEnvironment m = SplitEnvironment
  { splitMembers :: UserCapabilities m
  , splitAdmins :: UserCapabilities m
  }

adminUser :: Brick UserInput () UserError UserCapabilities UserOutput
adminUser = user {brickKey = BrickKey "admin-user"}

recordingUsers :: (Monad m) => (Text -> m ()) -> UserCapabilities m
recordingUsers note =
  UserCapabilities
    { findUser = const (pure Nothing)
    , createUser = \input -> Right (UserOutput (UserId (email input))) <$ note (email input)
    }

splitEnvironment :: SplitEnvironment (State [Text])
splitEnvironment =
  SplitEnvironment
    { splitMembers = recordingUsers (\identifier -> modify (<> ["member:" <> identifier]))
    , splitAdmins = recordingUsers (\identifier -> modify (<> ["admin:" <> identifier]))
    }

splitBricks :: BrickRegistry SplitEnvironment
splitBricks =
  registerBrick adminUser splitAdmins (UserInput "Roger Waters" "roger@pinkfloyd.test")
    . registerBrick user splitMembers (UserInput "Syd Barrett" "syd@pinkfloyd.test")
    $ emptyBricks
