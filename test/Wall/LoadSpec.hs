module Wall.LoadSpec (spec) where

import Data.Aeson (toJSON)
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  registry <- runIO (exampleBricks <$> newIORef emptyWorld)
  let blueprint = graphOf "the-wall" seedPost
      hasError needle = any (T.isInfixOf needle)
      rewireLaid identifier update =
        map
          (\laid -> if laidId laid == identifier then update laid else laid)
          (blueprintLaid blueprint)
  describe "loadBlueprint" $ do
    it "round-trips graphOf output through the registry" $ do
      case loadBlueprint registry (toJSON blueprint) of
        Left errors -> fail (show errors)
        Right loaded -> length loaded `shouldBe` 4

    it "comfortably numb: flags type mismatches per edge" $ do
      let rewired =
            rewireLaid "b3" $ \laid ->
              laid {laidDependencies = Map.insert "author" "b2" (laidDependencies laid)}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rewired}) of
        Left errors -> errors `shouldSatisfy` hasError "expected UserOutput"
        Right _ -> fail "expected a lint failure"

    it "flags dependencies that point at later bricks" $ do
      let rewired =
            rewireLaid "b2" $ \laid ->
              laid {laidDependencies = Map.insert "admin" "b3" (laidDependencies laid)}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rewired}) of
        Left errors -> errors `shouldSatisfy` hasError "earlier"
        Right _ -> fail "expected a lint failure"

    it "we don't need no education: flags unknown bricks" $ do
      let rewritten =
            rewireLaid "b0" $ \laid -> laid {laidBrick = BrickKey "deadbeef:bogus"}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rewritten}) of
        Left _ -> pure () :: IO ()
        Right _ -> fail "expected a lint failure"

    it "empty spaces: flags missing slots" $ do
      let rewired =
            rewireLaid "b2" $ \laid ->
              laid {laidDependencies = Map.delete "member" (laidDependencies laid)}
      case loadBlueprint registry (toJSON blueprint {blueprintLaid = rewired}) of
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
                  "b3" -> laid {laidDependencies = Map.insert "author" "b2" (laidDependencies laid)}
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

    it "still reports the rest when a brick is unknown" $ do
      let broken =
            map
              ( \laid -> case laidId laid of
                  "b0" -> laid {laidBrick = BrickKey "deadbeef:bogus"}
                  "b2" -> laid {laidDependencies = Map.insert "admin" "b3" (laidDependencies laid)}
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
