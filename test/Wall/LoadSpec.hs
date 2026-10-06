module Wall.LoadSpec (spec) where

import Data.Aeson (toJSON)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  let blueprint = graphOf "the-wall" seedPost
      hasError needle = any (T.isInfixOf needle)
      rewireBrick identifier update =
        map
          (\brick -> if brickId brick == identifier then update brick else brick)
          (blueprintBricks blueprint)
  describe "loadBlueprint" $ do
    it "round-trips graphOf output through the registry" $ do
      case loadBlueprint exampleMolds (toJSON blueprint) of
        Left errors -> fail (show errors)
        Right bricks -> length bricks `shouldBe` 4

    it "comfortably numb: flags type mismatches per edge" $ do
      let rewired =
            rewireBrick "b3" $ \brick ->
              brick {brickDependencies = Map.insert "author" "b2" (brickDependencies brick)}
      case loadBlueprint exampleMolds (toJSON blueprint {blueprintBricks = rewired}) of
        Left errors -> errors `shouldSatisfy` hasError "expected UserOutput"
        Right _ -> fail "expected a lint failure"

    it "flags dependencies that point at later bricks" $ do
      let rewired =
            rewireBrick "b2" $ \brick ->
              brick {brickDependencies = Map.insert "admin" "b3" (brickDependencies brick)}
      case loadBlueprint exampleMolds (toJSON blueprint {blueprintBricks = rewired}) of
        Left errors -> errors `shouldSatisfy` hasError "earlier"
        Right _ -> fail "expected a lint failure"

    it "we don't need no education: flags unknown molds" $ do
      let rewritten =
            rewireBrick "b0" $ \brick -> brick {brickMold = MoldKey "deadbeef:bogus"}
      case loadBlueprint exampleMolds (toJSON blueprint {blueprintBricks = rewritten}) of
        Left _ -> pure () :: IO ()
        Right _ -> fail "expected a lint failure"

    it "empty spaces: flags missing slots" $ do
      let rewired =
            rewireBrick "b2" $ \brick ->
              brick {brickDependencies = Map.delete "member" (brickDependencies brick)}
      case loadBlueprint exampleMolds (toJSON blueprint {blueprintBricks = rewired}) of
        Left errors -> errors `shouldSatisfy` hasError "missing"
        Right _ -> fail "expected a lint failure"

    it "the trial: accumulates independent faults in one pass" $ do
      let broken =
            map
              ( \brick -> case brickId brick of
                  "b0" -> brick {brickMold = MoldKey "deadbeef:bogus"}
                  "b2" -> brick {brickDependencies = Map.delete "member" (brickDependencies brick)}
                  "b3" -> brick {brickDependencies = Map.insert "author" "b2" (brickDependencies brick)}
                  _ -> brick
              )
              (blueprintBricks blueprint)
      case loadBlueprint exampleMolds (toJSON blueprint {blueprintBricks = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "unknown mold"
          errors `shouldSatisfy` hasError "dependencies.member: missing"
          errors `shouldSatisfy` hasError "expected UserOutput"
          length errors `shouldBe` 3
        Right _ -> fail "expected a lint failure"

    it "still reports the rest when a mold is unknown" $ do
      let broken =
            map
              ( \brick -> case brickId brick of
                  "b0" -> brick {brickMold = MoldKey "deadbeef:bogus"}
                  "b2" -> brick {brickDependencies = Map.insert "admin" "b3" (brickDependencies brick)}
                  _ -> brick
              )
              (blueprintBricks blueprint)
      case loadBlueprint exampleMolds (toJSON blueprint {blueprintBricks = broken}) of
        Left errors -> do
          errors `shouldSatisfy` hasError "unknown mold"
          errors `shouldSatisfy` hasError "must reference an earlier brick"
          hasError "b3 dependencies.author" errors `shouldBe` False
          length errors `shouldBe` 2
        Right _ -> fail "expected a lint failure"
