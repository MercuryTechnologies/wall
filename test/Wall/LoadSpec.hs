module Wall.LoadSpec (spec) where

import Data.Aeson (eitherDecode, toJSON)
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture

spec :: Spec
spec = do
  registry <- runIO (exampleBricks <$> newIORef emptyWorld)
  let blueprint = graphOf "the-wall" seedPost
      hasError needle = any (T.isInfixOf needle)
      rebondLaid identifier update =
        map
          (\laid -> if laidId laid == identifier then update laid else laid)
          (blueprintLaid blueprint)
  describe "loadBlueprint" $ do
    it "round-trips graphOf output through the registry" $ do
      case loadBlueprint registry (toJSON blueprint) of
        Left errors -> fail (show errors)
        Right loaded -> length loaded `shouldBe` 4

    it "comfortably numb: flags type mismatches per edge" $ do
      let rebonded =
            rebondLaid "b3" $ \laid ->
              laid {laidDependencies = Map.insert "author" (Single "b2") (laidDependencies laid)}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rebonded}) of
        Left errors -> errors `shouldSatisfy` hasError "expected UserOutput"
        Right _ -> fail "expected a lint failure"

    it "flags dependencies that point at later bricks" $ do
      let rebonded =
            rebondLaid "b2" $ \laid ->
              laid {laidDependencies = Map.insert "admin" (Single "b3") (laidDependencies laid)}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rebonded}) of
        Left errors -> errors `shouldSatisfy` hasError "earlier"
        Right _ -> fail "expected a lint failure"

    it "we don't need no education: flags unknown bricks" $ do
      let rewritten =
            rebondLaid "b0" $ \laid -> laid {laidBrick = BrickKey "deadbeef:bogus"}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rewritten}) of
        Left _ -> pure () :: IO ()
        Right _ -> fail "expected a lint failure"

    it "empty spaces: flags missing slots" $ do
      let rebonded =
            rebondLaid "b2" $ \laid ->
              laid {laidDependencies = Map.delete "member" (laidDependencies laid)}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rebonded}) of
        Left errors -> errors `shouldSatisfy` hasError "missing"
        Right _ -> fail "expected a lint failure"

    it "flags duplicate laid ids" $ do
      let doubled = blueprintLaid blueprint ++ take 1 (blueprintLaid blueprint)
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = doubled}) of
        Left errors -> errors `shouldSatisfy` hasError "laid b0: duplicate brick id"
        Right _ -> fail "expected a lint failure"

    it "the trial: accumulates independent faults in one pass" $ do
      let broken =
            map
              ( \laid -> case laidId laid of
                  "b0" -> laid {laidBrick = BrickKey "deadbeef:bogus"}
                  "b2" -> laid {laidDependencies = Map.delete "member" (laidDependencies laid)}
                  "b3" -> laid {laidDependencies = Map.insert "author" (Single "b2") (laidDependencies laid)}
                  _ -> laid
              )
              (blueprintLaid blueprint)
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "unknown brick"
          errors `shouldSatisfy` hasError "dependencies.member: missing"
          errors `shouldSatisfy` hasError "expected UserOutput"
          length errors `shouldBe` 3
        Right _ -> fail "expected a lint failure"

    it "wish you were here: a JSON-authored fan-in blueprint loads" $ do
      case eitherDecode seedBandJson of
        Left err -> fail err
        Right value -> case loadBlueprint registry value of
          Left errors -> fail (show errors)
          Right loaded -> length loaded `shouldBe` 6

    it "lint checks every element of a list slot on its own" $ do
      let teamAndBand = graphOf "team-and-band" $ do
            seeded <- seedTeam
            lay band (BandInput "Pink Floyd") (bandDependencies (seededAdmin seeded) [seededMember seeded])
          broken =
            map
              ( \laid ->
                  if laidId laid == "b3"
                    then laid {laidDependencies = Map.insert "members" (Course ["b1", "b2", "b3", "b9"]) (laidDependencies laid)}
                    else laid
              )
              (blueprintLaid teamAndBand)
      case loadBlueprint registry (toJSON teamAndBand {blueprintLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "b3 dependencies.members[1]: expected UserOutput, brick b2 produces TeamOutput"
          errors `shouldSatisfy` hasError "b3 dependencies.members[2]: must reference an earlier brick, b3 comes later"
          errors `shouldSatisfy` hasError "b3 dependencies.members[3]: unknown brick b9"
          length errors `shouldBe` 3
        Right _ -> fail "expected a lint failure"

    it "lint rejects a list where one brick is expected, and one brick where a list is expected" $ do
      let bandBlueprint = graphOf "band" seedBand
          broken =
            map
              ( \laid ->
                  if laidId laid == "b5"
                    then laid {laidDependencies = Map.fromList [("manager", Course ["b0"]), ("members", Single "b1")]}
                    else laid
              )
              (blueprintLaid bandBlueprint)
      case loadBlueprint registry (toJSON bandBlueprint {blueprintLaid = broken}) of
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
              (blueprintLaid blueprint)
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "unknown brick"
          errors `shouldSatisfy` hasError "must reference an earlier brick"
          hasError "b3 dependencies.author" errors `shouldBe` False
          length errors `shouldBe` 2
        Right _ -> fail "expected a lint failure"
