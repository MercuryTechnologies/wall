module Wall.RunnerSpec (spec) where

import Control.Monad (void)
import Control.Monad.Trans.State.Strict (modify, runState)
import Data.Aeson (eitherDecode, encode, toJSON)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

import Wall
import Wall.Fixture
import Wall.Fixture.Billing qualified as Billing
import Wall.Fixture.Colliding (billingRegistry, collidingMasons)
import Wall.Fixture.Split

spec :: Spec
spec = do
  let runWall laids = do
        world <- newIORef emptyWorld
        let plan = (planOf "the-wall" (noOutput <$ seedPost)) {planLaid = laids}
        case loadPlan demoRegistry plan of
          Left errors -> fail (show errors)
          Right loaded -> do
            outcome <- runLoaded (demoMasons (worldMasons world)) loaded
            pure (world, outcome)
  describe "runLoaded" $ do
    it "outside the wall: runs the seed-post graph end to end" $ do
      (world, outcome) <- runWall (planLaid (planOf "the-wall" (noOutput <$ seedPost)))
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

    it "gives every failure a message" $
      mapM_
        (\e -> postFailure e `shouldSatisfy` (not . T.null))
        [minBound .. maxBound :: PostError]

    it "echoes: every laid brick reaches its mason, so a repeated lay hits the duplicate check" $ do
      let repeated = planOf "repeated" $ do
            seeded <- seedTeam
            _ <- welcome seeded
            noOutput
              <$ lay
                post
                (PostInput "Another Brick in the Wall, Part II" "We don't need no education")
                (PostReferences (seededAdmin seeded) (seededTeam seeded))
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
          (RunCauseBrick (postFailure DuplicatePost))
      Map.keys (runCommitted outcome) `shouldBe` map BrickId ["b0", "b1", "b2", "b3"]
      encode failure `shouldSatisfy` \bytes ->
        T.isInfixOf (postFailure DuplicatePost) (TL.toStrict (TLE.decodeUtf8 bytes))
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldPosts finalWorld) `shouldBe` 1

    it "the wall: the runner rejects an invalid input handed to it directly" $ do
      let entry =
            LoadedBrick
              { loadedId = "solo"
              , loadedBrick = user
              , loadedInput = UserInput "Nick Mason" "not-an-email"
              , loadedDependencies = Map.empty
              }
      world <- newIORef emptyWorld
      outcome <- runLoadedBricks (demoMasons (worldMasons world)) [entry]
      runFailure outcome
        `shouldBe` Just
          ( RunError
              "solo"
              (BrickKey "user")
              (RunCauseValidation (userFailure (InvalidEmail "not-an-email") :| []))
          )

    it "don't leave me now: passing a reference twice creates one user" $ do
      let shared = planOf "shared" $ do
            admin <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            member <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") ()
            seeded <- lay team (TeamInput "Pink Floyd") (TeamReferences admin member)
            noOutput <$ lay post (PostInput "Echoes" "Overhead the albatross") (PostReferences admin seeded)
      map laidId (planLaid shared) `shouldBe` ["b0", "b1", "b2", "b3"]
      (world, outcome) <- runWall (planLaid shared)
      runFailure outcome `shouldBe` Nothing
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2
      length (worldPosts finalWorld) `shouldBe` 1

    it "set the controls: a Haskell-authored fan-in hands every member to the band" $ do
      (world, outcome) <- runWall (planLaid (planOf "set-the-controls" (noOutput <$ seedBand)))
      runFailure outcome `shouldBe` Nothing
      finalWorld <- readIORef world
      worldBands finalWorld
        `shouldBe` [(BandInput "Pink Floyd", map UserId ["u1", "u2", "u3", "u4"])]

    it "wish you were here: a JSON-authored fan-in runs the same as the Haskell one" $ do
      world <- newIORef emptyWorld
      plan <- either fail pure (eitherDecode seedBandJson)
      report <- runPlan demoRegistry (demoMasons (worldMasons world)) plan
      case report of
        Left failure -> expectationFailure (show failure)
        Right (RunReport {reportLog}) -> do
          runLogFailure reportLog `shouldBe` Nothing
          map recordId (runLogRecords reportLog)
            `shouldBe` ["steve", "syd", "roger", "rick", "nick", "floyd"]
      finalWorld <- readIORef world
      worldBands finalWorld
        `shouldBe` [(BandInput "Pink Floyd", map UserId ["u1", "u2", "u3", "u4"])]

    it "an empty list slot loads, and the mason's own check decides" $ do
      let solo = planOf "solo" $ do
            manager <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            noOutput <$ lay band (BandInput "Pink Floyd") (BandReferences manager [])
      (world, outcome) <- runWall (planLaid solo)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "band") (RunCauseBrick (bandFailure BandHasNoMembers)))
      finalWorld <- readIORef world
      worldBands finalWorld `shouldBe` []

    it "the runner flags distinct ids whose dependency outputs are identical as a duplicate unique key" $ do
      let aliased = planOf "aliased" $ do
            first <- lay Billing.billingUser (Billing.BillingUserInput "pro") ()
            second <- lay Billing.billingUser (Billing.BillingUserInput "pro") ()
            _ <- lay Billing.invoice (Billing.InvoiceInput 10) first
            _ <- lay Billing.invoice (Billing.InvoiceInput 10) second
            pure noOutput
      report <- runPlan billingRegistry collidingMasons aliased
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
            pure noOutput
      report <- runPlan billingRegistry collidingMasons distinct
      case report of
        Left failure -> expectationFailure (show failure)
        Right (RunReport {reportLog}) -> runLogFailure reportLog `shouldBe` Nothing

    it "the thin ice: a mason can refuse before any mutation" $ do
      let solo = planOf "solo" $ do
            only <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            noOutput <$ lay team (TeamInput "One Man Band") (TeamReferences only only)
      (world, outcome) <- runWall (planLaid solo)
      runFailure outcome
        `shouldBe` Just
          (RunError "b1" (BrickKey "team") (RunCauseBrick (teamFailure TeamNeedsTwoPeople)))
      Map.keys (runCommitted outcome) `shouldBe` [BrickId "b0"]
      finalWorld <- readIORef world
      worldTeams finalWorld `shouldBe` []

    it "reuses existing users when the same layout runs twice against one world" $ do
      world <- newIORef emptyWorld
      let plan = planOf "the-wall" (noOutput <$ seedPost)
          runOnce = runPlan demoRegistry (demoMasons (worldMasons world)) plan
      first <- runOnce
      second <- runOnce
      case (first, second) of
        (Right firstReport, Left (RunBricksFailed secondReport)) -> do
          runLogFailure (reportLog firstReport) `shouldBe` Nothing
          runLogFailure (reportLog secondReport) `shouldBe` Just (RunError "b3" (BrickKey "post") (RunCauseBrick (postFailure DuplicatePost)))
          map recordOutput (take 2 (runLogRecords (reportLog secondReport)))
            `shouldBe` map recordOutput (take 2 (runLogRecords (reportLog firstReport)))
        _ -> expectationFailure "expected both runs to load"
      finalWorld <- readIORef world
      length (worldUsers finalWorld) `shouldBe` 2

    it "fails when the email is taken by a different user" $ do
      world <- newIORef emptyWorld
      let runUser name =
            runPlan
              demoRegistry
              (demoMasons (worldMasons world))
              (planOf "one" (noOutput <$ lay user (UserInput name "syd@pinkfloyd.test") ()))
      _ <- runUser "Syd Barrett"
      second <- runUser "Roger Waters"
      case second of
        Left (RunBricksFailed report) ->
          runLogFailure (reportLog report)
            `shouldBe` Just (RunError "b0" (BrickKey "user") (RunCauseBrick (userFailure (DuplicateEmail "syd@pinkfloyd.test"))))
        other -> expectationFailure (show (void other))

  describe "masons" $ do
    it "runs in a pure monad" $ do
      let plan = planOf "pure" (noOutput <$ lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ())
          (report, notes) =
            runState
              (runPlan splitRegistry splitMasonsNoted plan)
              []
      case report of
        Left failure -> expectationFailure (show failure)
        Right (RunReport {reportLog}) -> runLogFailure reportLog `shouldBe` Nothing
      notes `shouldBe` ["member:syd@pinkfloyd.test"]

    it "gives two bricks sharing an input type separate implementations" $ do
      let plan = planOf "split" $ do
            _ <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            noOutput <$ lay adminUser (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
          (report, notes) =
            runState
              (runPlan splitRegistry splitMasonsNoted plan)
              []
      case report of
        Left failure -> expectationFailure (show failure)
        Right (RunReport {reportLog}) -> runLogFailure reportLog `shouldBe` Nothing
      notes `shouldBe` ["member:syd@pinkfloyd.test", "admin:roger@pinkfloyd.test"]

    it "runs one loaded plan in IO and in State" $ do
      let plan = planOf "one" (noOutput <$ lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ())
      loaded <- either (fail . show) pure (loadPlan splitRegistry plan)
      noted <- newIORef []
      ioResult <-
        run
          ( splitMasons
              ( recordingMasons
                  (\identifier -> modifyIORef' noted (<> ["member:" <> identifier]))
                  (\identifier -> modifyIORef' noted (<> ["admin:" <> identifier]))
              )
          )
          loaded
      let (stateResult, stateNotes) = runState (run splitMasonsNoted loaded) []
      fmap fst ioResult `shouldBe` Right ()
      fmap fst stateResult `shouldBe` Right ()
      readIORef noted `shouldReturn` stateNotes
  where
    splitMasonsNoted =
      splitMasons
        ( recordingMasons
            (\identifier -> modify (<> ["member:" <> identifier]))
            (\identifier -> modify (<> ["admin:" <> identifier]))
        )
