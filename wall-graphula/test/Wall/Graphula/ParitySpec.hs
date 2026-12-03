module Wall.Graphula.ParitySpec (spec) where

import Data.Aeson (toJSON)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (typeRep)
import Database.Persist (Entity (..))
import Database.Persist.Sql (toSqlKey)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldReturn, shouldSatisfy)
import Wall
import Wall.Graphula
import Wall.Graphula.Support

outcomeOf :: GraphulaRun a -> Maybe GenerationFailure
outcomeOf run = either Just (const Nothing) (graphulaOutcome run)

laidKeys :: GraphulaRun a -> [BrickKey]
laidKeys = map laidBrick . planLaid . graphulaPlan

sharedSchool :: GraphulaT s IO (Outputs s ())
sharedSchool = do
  first <- node buildSchool () (edit (\school -> school {schoolName = "The Archives"}))
  _ <- node buildTeacher (placedReference first) mempty
  second <- node buildSchool () (edit (\school -> school {schoolName = "The Archives"}))
  _ <- node buildStudent (placedReference second) mempty
  pure noOutput

spec :: Spec
spec = do
  describe "simpleSpec" $ do
    it "creates a six node graph and a populated database" $
      runGenerated 0 simpleGraph $ \backend run -> do
        outcomeOf run `shouldBe` Nothing
        length (runLogRecords (graphulaLog run)) `shouldBe` 6
        length (planLaid (graphulaPlan run)) `shouldBe` 6
        length <$> selectRows @Student backend `shouldReturn` 2
        length <$> selectRows @Enrollment backend `shouldReturn` 1

    it "returns the real key of the placed entity" $
      runGeneratedOutputs 0 simpleGraph $ \backend run -> case graphulaOutcome run of
        Left failure -> expectationFailure (show failure)
        Right enrollmentKey -> do
          enrollments <- selectRows @Enrollment backend
          map entityKey enrollments `shouldBe` [enrollmentKey]

    it "replays the layout to the same typed key" $
      runGeneratedOutputs 3 simpleGraph $ \_ run ->
        case (graphulaOutcome run, graphulaLayout run) of
          (Right key, Just layout) ->
            withSqliteCapabilities migrateAll $ \_ capabilities -> do
              replayed <- runLayout universityRegistry (entityMasons capabilities) layout
              fmap fst replayed `shouldBe` Right key
          _ -> expectationFailure "expected a successful run with a layout"

    it "emits a layout that lints and replays to identical rows" $
      runGenerated 3 simpleGraph $ \backend run -> do
        original <- tableRows backend
        replay (graphulaPlan run) $ \replayed report -> do
          runLogFailure (reportLog report) `shouldBe` Nothing
          tableRows replayed `shouldReturn` original

  describe "seed specs" $ do
    it "reproduces the same layout for the same seed" $ do
      first <- runGenerated 11 simpleGraph (\_ run -> pure (graphulaPlan run))
      second <- runGenerated 11 simpleGraph (\_ run -> pure (graphulaPlan run))
      first `shouldBe` second

    it "draws a different layout for a different seed" $ do
      first <- runGenerated 1 simpleGraph (\_ run -> pure (graphulaPlan run))
      second <- runGenerated 2 simpleGraph (\_ run -> pure (graphulaPlan run))
      first `shouldNotBe` second

  describe "generationFailureSpec" $ do
    it "fails an impossible keyed collision after the insert attempts"
      $ runGenerated
        0
        ( do
            _ <- nodeKeyed buildSchool (toSqlKey 1) () (edit (\school -> school {schoolName = "The Archives"}))
            noOutput <$ nodeKeyed buildSchool (toSqlKey 1) () (edit (\school -> school {schoolName = "The Medica"}))
        )
      $ \backend run -> do
        outcomeOf run `shouldBe` Just (GenerationFailureMaxAttemptsToInsert (typeRep (Proxy @School)))
        laidKeys run `shouldBe` [BrickKey "school-keyed"]
        length <$> selectRows @School backend `shouldReturn` 1

    it "fails constraints that nothing satisfies" $
      runGenerated 0 (noOutput <$ node buildSchool () (constrain (const False))) $ \_ run -> do
        outcomeOf run `shouldBe` Just (GenerationFailureMaxAttemptsToConstrain (typeRep (Proxy @School)))
        laidKeys run `shouldBe` []

    it "fails a unique collision when every attempt regenerates the same input"
      $ runGenerated
        0
        ( do
            _ <- node buildSchool () (edit (\school -> school {schoolName = "The Archives"}))
            noOutput <$ node buildSchool () (edit (\school -> school {schoolName = "The Archives"}))
        )
      $ \_ run ->
        outcomeOf run `shouldBe` Just (GenerationFailureMaxAttemptsToInsert (typeRep (Proxy @School)))

    it "honours the configured attempt limits"
      $ runGeneratedWith
        (\config -> config {graphulaMaxConstrainAttempts = 1})
        0
        (noOutput <$ node buildSchool () (constrain (const False)))
      $ \_ run -> outcomeOf run `shouldSatisfy` (/= Nothing)

  describe "retry loops" $ do
    it "regenerates the input when an insert fails, laying only the committed attempt" $
      withSqliteCapabilities migrateAll $ \backend capabilities -> do
        flaky <- failingFirst 2 capabilities
        run <- runGraphulaT (graphulaConfig "retry" 5) flaky (noOutput <$ node buildSchool () mempty)
        outcomeOf run `shouldBe` Nothing
        length (planLaid (graphulaPlan run)) `shouldBe` 1
        schools <- selectRows @School backend
        map (toJSON . entityVal) schools `shouldBe` map laidInputs (planLaid (graphulaPlan run))

    it "numbers committed bricks without gaps after retries" $
      withSqliteCapabilities migrateAll $ \_ capabilities -> do
        flaky <- failingFirst 3 capabilities
        run <- runGraphulaT (graphulaConfig "retry" 5) flaky simpleGraph
        outcomeOf run `shouldBe` Nothing
        map laidId (planLaid (graphulaPlan run)) `shouldBe` ["b0", "b1", "b2", "b3", "b4", "b5"]

  describe "NodeOptions" $ do
    it "applies edits right to left"
      $ runGenerated
        0
        ( do
            school <- node buildSchool () mempty
            noOutput
              <$ node
                buildTeacher
                (placedReference school)
                ( edit (\t -> t {teacherInputName = teacherInputName t <> "!"})
                    <> edit (\t -> t {teacherInputName = "Kilvin"})
                )
        )
      $ \backend _ ->
        map (teacherName . entityVal) <$> selectRows @Teacher backend `shouldReturn` ["Kilvin!"]

    it "retries until a constraint holds"
      $ runGenerated
        0
        ( noOutput
            <$ node
              buildSchool
              ()
              (constrain (\school -> T.length (schoolName school) > 3))
        )
      $ \backend run -> do
        outcomeOf run `shouldBe` Nothing
        schools <- selectRows @School backend
        map (T.length . schoolName . entityVal) schools `shouldSatisfy` all (> 3)

  describe "loggingSpec" $ do
    it "logs every committed brick with its realized input and output" $
      runGenerated 0 simpleGraph $ \_ run -> do
        let records = runLogRecords (graphulaLog run)
        map recordBrick records
          `shouldBe` map BrickKey ["school", "teacher", "course", "student", "student", "enrollment"]
        map recordId records `shouldBe` ["b0", "b1", "b2", "b3", "b4", "b5"]
        fmap recordOutput (find ((== "b0") . recordId) records) `shouldBe` Just (toJSON (toSqlKey 1 :: SchoolId))
        map recordInput records `shouldBe` map laidInputs (planLaid (graphulaPlan run))

    it "keeps the committed prefix when a later node fails"
      $ runGenerated
        0
        ( do
            _ <- node buildSchool () mempty
            noOutput <$ node buildSchool () (constrain (const False))
        )
      $ \_ run -> do
        length (runLogRecords (graphulaLog run)) `shouldBe` 1
        length (planLaid (graphulaPlan run)) `shouldBe` 1

  describe "idempotent spec" $ do
    it "reuses an existing entity at node time"
      $ runGeneratedWith
        (\config -> config {graphulaIdempotent = True})
        0
        sharedSchool
      $ \backend run -> do
        outcomeOf run `shouldBe` Nothing
        length <$> selectRows @School backend `shouldReturn` 1
        laidKeys run `shouldBe` map BrickKey ["school", "teacher", "student"]

    it "shows reuse as a shared brick id in the dumped layout"
      $ runGeneratedWith
        (\config -> config {graphulaIdempotent = True})
        0
        sharedSchool
      $ \_ run -> do
        let slots = map (fmap toJSON . Map.lookup "school" . laidDependencies) (planLaid (graphulaPlan run))
        slots `shouldBe` [Nothing, Just (toJSON ("b0" :: Text)), Just (toJSON ("b0" :: Text))]

    it "replays the idempotent layout to the same rows"
      $ runGeneratedWith
        (\config -> config {graphulaIdempotent = True})
        0
        sharedSchool
      $ \backend run -> do
        original <- tableRows backend
        replay (graphulaPlan run) $ \replayed _ -> tableRows replayed `shouldReturn` original

    it "fails the duplicate when not idempotent" $
      runGenerated 0 sharedSchool $ \_ run ->
        outcomeOf run `shouldBe` Just (GenerationFailureMaxAttemptsToInsert (typeRep (Proxy @School)))
