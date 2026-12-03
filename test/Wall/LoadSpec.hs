module Wall.LoadSpec (spec) where

import Data.Aeson (Result (..), Value, eitherDecode, fromJSON, object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture
import Wall.Fixture.Colliding (billingRegistry)

decodedPlan :: Value -> Plan
decodedPlan value = case fromJSON value of
  Success plan -> plan
  Error err -> error err

spec :: Spec
spec = do
  let registry = demoRegistry
      layout = planOf "the-wall" (noOutput <$ seedPost)
      hasError needle = any (T.isInfixOf needle)
      rebondLaid identifier update =
        map
          (\laid -> if laidId laid == identifier then update laid else laid)
          (planLaid layout)
  describe "loadPlan" $ do
    it "round-trips planOf output through the registry" $ do
      case loadPlan registry layout of
        Left errors -> fail (show errors)
        Right loaded -> length (loadedBricks loaded) `shouldBe` 4

    it "comfortably numb: flags type mismatches per edge" $ do
      let rebonded =
            rebondLaid "b3" $ \laid ->
              laid {laidDependencies = Map.insert "author" (Single "b2") (laidDependencies laid)}
      case loadPlan registry (layout {planLaid = rebonded}) of
        Left errors -> errors `shouldSatisfy` hasError "expected Wall.Fixture.UserOutput"
        Right _ -> fail "expected a lint failure"

    it "flags dependencies that point at later bricks" $ do
      let rebonded =
            rebondLaid "b2" $ \laid ->
              laid {laidDependencies = Map.insert "admin" (Single "b3") (laidDependencies laid)}
      case loadPlan registry (layout {planLaid = rebonded}) of
        Left errors -> errors `shouldSatisfy` hasError "earlier"
        Right _ -> fail "expected a lint failure"

    it "we don't need no education: flags unknown bricks" $ do
      let rewritten =
            rebondLaid "b0" $ \laid -> laid {laidBrick = BrickKey "deadbeef:bogus"}
      case loadPlan registry (layout {planLaid = rewritten}) of
        Left _ -> pure () :: IO ()
        Right _ -> fail "expected a lint failure"

    it "empty spaces: flags missing slots" $ do
      let rebonded =
            rebondLaid "b2" $ \laid ->
              laid {laidDependencies = Map.delete "member" (laidDependencies laid)}
      case loadPlan registry (layout {planLaid = rebonded}) of
        Left errors -> errors `shouldSatisfy` hasError "missing"
        Right _ -> fail "expected a lint failure"

    it "flags duplicate laid ids" $ do
      let doubled = planLaid layout ++ take 1 (planLaid layout)
      case loadPlan registry (layout {planLaid = doubled}) of
        Left errors -> errors `shouldSatisfy` hasError "laid b0: duplicate brick id"
        Right _ -> fail "expected a lint failure"

    it "flags inputs rejected by brick input validation" $ do
      let badEmail = planOf "bad-email" $ do
            _ <- lay user (UserInput "Nick Mason" "not-an-email") ()
            pure noOutput
      case loadPlan registry badEmail of
        Left errors -> errors `shouldSatisfy` hasError "invalid email: not-an-email"
        Right _ -> fail "expected a lint failure"

    it "stop: input validation rejects an empty title before anything runs" $ do
      let faulty =
            rebondLaid "b3" $ \laid ->
              laid
                { laidInputs =
                    object ["title" .= ("" :: Text), "body" .= ("We don't need no education" :: Text)]
                }
      case loadPlan registry (layout {planLaid = faulty}) of
        Left errors -> errors `shouldSatisfy` hasError "title is empty"
        Right _ -> fail "expected a lint failure"

    it "flags duplicate unique keys within a layout" $ do
      let doubled = planOf "doubled" $ do
            _ <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            _ <- lay user (UserInput "Roger Waters Jr." "roger@pinkfloyd.test") ()
            pure noOutput
      case loadPlan registry doubled of
        Left errors -> errors `shouldSatisfy` hasError "duplicate unique key"
        Right _ -> fail "expected a lint failure"

    it "flags the same input under the same dependency as a duplicate unique key" $ do
      let doubled = planOf "doubled-band" $ do
            manager <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            _ <- lay band (BandInput "Pink Floyd") (BandReferences manager [])
            _ <- lay band (BandInput "Pink Floyd") (BandReferences manager [])
            pure noOutput
      case loadPlan registry doubled of
        Left errors -> errors `shouldSatisfy` hasError "b2: duplicate unique key [\"Pink Floyd\", b0] (already laid b1)"
        Right _ -> fail "expected a lint failure"

    it "allows the same input under a different dependency" $ do
      let separate = planOf "separate-bands" $ do
            steve <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            bob <- lay user (UserInput "Bob Klose" "bob@pinkfloyd.test") ()
            _ <- lay band (BandInput "Pink Floyd") (BandReferences steve [])
            _ <- lay band (BandInput "Pink Floyd") (BandReferences bob [])
            pure noOutput
      case loadPlan registry separate of
        Left errors -> fail (show errors)
        Right loaded -> length (loadedBricks loaded) `shouldBe` 4

    it "the trial: accumulates independent faults in one pass" $ do
      let broken =
            map
              ( \laid -> case laidId laid of
                  "b0" -> laid {laidBrick = BrickKey "deadbeef:bogus"}
                  "b2" -> laid {laidDependencies = Map.delete "member" (laidDependencies laid)}
                  "b3" -> laid {laidDependencies = Map.insert "author" (Single "b2") (laidDependencies laid)}
                  _ -> laid
              )
              (planLaid layout)
      case loadPlan registry (layout {planLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "unknown brick"
          errors `shouldSatisfy` hasError "dependencies.member: missing"
          errors `shouldSatisfy` hasError "expected Wall.Fixture.UserOutput"
          length errors `shouldBe` 3
        Right _ -> fail "expected a lint failure"

    it "names both sides of a mismatch between same-named types in different modules" $ do
      let clashing =
            object
              [ "name" .= ("clash" :: Text)
              , "laid"
                  .= [ object
                         [ "id" .= ("b0" :: Text)
                         , "brick" .= ("user" :: Text)
                         , "inputs" .= object ["fullName" .= ("Syd Barrett" :: Text), "email" .= ("syd@pinkfloyd.test" :: Text)]
                         , "dependencies" .= object []
                         ]
                     , object
                         [ "id" .= ("b1" :: Text)
                         , "brick" .= ("invoice" :: Text)
                         , "inputs" .= object ["amount" .= (10 :: Int)]
                         , "dependencies" .= object ["customer" .= ("b0" :: Text)]
                         ]
                     ]
              ]
      case loadPlan billingRegistry (decodedPlan clashing) of
        Left errors ->
          errors
            `shouldSatisfy` hasError
              "b1 dependencies.customer: expected Wall.Fixture.Billing.UserOutput, brick b0 produces Wall.Fixture.UserOutput"
        Right _ -> fail "expected a lint failure"

    it "wish you were here: a JSON-authored fan-in layout loads" $ do
      case eitherDecode seedBandJson of
        Left err -> fail err
        Right value -> case loadPlan registry (decodedPlan value) of
          Left errors -> fail (show errors)
          Right loaded -> length (loadedBricks loaded) `shouldBe` 6

    it "lint checks every element of a list slot on its own" $ do
      let teamAndBand = planOf "team-and-band" $ do
            seeded <- seedTeam
            noOutput <$ lay band (BandInput "Pink Floyd") (BandReferences (seededAdmin seeded) [seededMember seeded])
          broken =
            map
              ( \laid ->
                  if laidId laid == "b3"
                    then laid {laidDependencies = Map.insert "members" (Course ["b1", "b2", "b3", "b9"]) (laidDependencies laid)}
                    else laid
              )
              (planLaid teamAndBand)
      case loadPlan registry (teamAndBand {planLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "b3 dependencies.members[1]: expected Wall.Fixture.UserOutput, brick b2 produces Wall.Fixture.TeamOutput"
          errors `shouldSatisfy` hasError "b3 dependencies.members[2]: must reference an earlier brick, b3 comes later"
          errors `shouldSatisfy` hasError "b3 dependencies.members[3]: unknown brick b9"
          length errors `shouldBe` 3
        Right _ -> fail "expected a lint failure"

    it "lint rejects a list where one brick is expected, and one brick where a list is expected" $ do
      let bandLayout = planOf "band" (noOutput <$ seedBand)
          broken =
            map
              ( \laid ->
                  if laidId laid == "b5"
                    then laid {laidDependencies = Map.fromList [("manager", Course ["b0"]), ("members", Single "b1")]}
                    else laid
              )
              (planLaid bandLayout)
      case loadPlan registry (bandLayout {planLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "b5 dependencies.manager: expected one brick id, got a list"
          errors `shouldSatisfy` hasError "b5 dependencies.members: expected a list of brick ids"
          length errors `shouldBe` 2
        Right _ -> fail "expected a lint failure"

    it "still reports the rest when a brick is unknown" $ do
      let broken =
            map
              ( \laid -> case laidId laid of
                  "b0" -> laid {laidBrick = BrickKey "deadbeef:bogus"}
                  "b2" -> laid {laidDependencies = Map.insert "admin" (Single "b3") (laidDependencies laid)}
                  _ -> laid
              )
              (planLaid layout)
      case loadPlan registry (layout {planLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "unknown brick"
          errors `shouldSatisfy` hasError "must reference an earlier brick"
          hasError "b3 dependencies.author" errors `shouldBe` False
          length errors `shouldBe` 2
        Right _ -> fail "expected a lint failure"
