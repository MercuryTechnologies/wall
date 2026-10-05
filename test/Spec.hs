module Main (main) where

import Control.Exception (evaluate)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Wall
import Wall.Fixture

main :: IO ()
main = hspec spec

spec :: Spec
spec = do
  describe "graphOf" $ do
    it "records nodes in lay order with wired deps" $ do
      let bp = graphOf "seed-post" seedPost
      bpNodes bp
        `shouldBe` [ BlueprintNode
                       "n0"
                       (brickKey user)
                       (object ["fullName" .= ("Ada Lovelace" :: Text), "email" .= ("ada@acme.test" :: Text)])
                       Map.empty
                   , BlueprintNode
                       "n1"
                       (brickKey user)
                       (object ["fullName" .= ("Grace Hopper" :: Text), "email" .= ("grace@acme.test" :: Text)])
                       Map.empty
                   , BlueprintNode
                       "n2"
                       (brickKey team)
                       (object ["teamName" .= ("Analytical Engine" :: Text)])
                       (Map.fromList [("admin", "n0"), ("member", "n1")])
                   , BlueprintNode
                       "n3"
                       (brickKey post)
                       (object ["title" .= ("Hello" :: Text), "body" .= ("First!" :: Text)])
                       (Map.fromList [("author", "n0"), ("team", "n2")])
                   ]

    it "ensure dedupes by uniqueBy" $ do
      let bp = graphOf "dedup" $ do
            _ <- ensure user (UserInput "A" "a@x.test") noDeps
            _ <- ensure user (UserInput "B" "a@x.test") noDeps
            pure ()
      length (bpNodes bp) `shouldBe` 1

    it "distinct unique keys create distinct nodes" $ do
      let bp = graphOf "no-dedup" $ do
            _ <- ensure user (UserInput "A" "a@x.test") noDeps
            _ <- ensure user (UserInput "B" "b@x.test") noDeps
            pure ()
      length (bpNodes bp) `shouldBe` 2

  describe "template and splice" $ do
    let bp = graphOf "seed-post" seedPost
    it "splicing preserves the template shape" $ do
      let filled =
            object
              [ "n1" .= object ["fullName" .= ("Grace Murray Hopper" :: Text)]
              , "n3" .= object ["title" .= ("Welcome" :: Text)]
              ]
      case spliceFill bp filled of
        Left err -> fail (T.unpack err)
        Right bp' -> templateShape (templateOf bp') `shouldBe` templateShape (templateOf bp)

    it "rejects unknown node ids in the fill" $ do
      spliceFill bp (object ["n9" .= object []]) `shouldSatisfy` isLeft

    it "rejects unknown fields in the fill" $ do
      spliceFill bp (object ["n0" .= object ["nickname" .= ("x" :: Text)]]) `shouldSatisfy` isLeft

  describe "loadBlueprint" $ do
    let bp = graphOf "seed-post" seedPost
        hasError needle = any (T.isInfixOf needle)
    it "round-trips graphOf output through the registry" $ do
      case loadBlueprint exampleBricks (toJSON bp) of
        Left errs -> fail (show errs)
        Right nodes -> length nodes `shouldBe` 4

    it "flags type mismatches per edge" $ do
      let rewired =
            [ if bnId n == "n3" then n {bnDeps = Map.insert "author" "n2" (bnDeps n)} else n
            | n <- bpNodes bp
            ]
      case loadBlueprint exampleBricks (toJSON bp {bpNodes = rewired}) of
        Left errs -> errs `shouldSatisfy` hasError "expected UserOutput"
        Right _ -> fail "expected a lint failure"

    it "flags deps that point at later nodes" $ do
      let rewired =
            [ if bnId n == "n2" then n {bnDeps = Map.insert "admin" "n3" (bnDeps n)} else n
            | n <- bpNodes bp
            ]
      case loadBlueprint exampleBricks (toJSON bp {bpNodes = rewired}) of
        Left errs -> errs `shouldSatisfy` hasError "earlier"
        Right _ -> fail "expected a lint failure"

    it "flags unknown bricks" $ do
      let rewritten =
            [ if bnId n == "n0" then n {bnBrick = BrickKey "deadbeef:bogus"} else n
            | n <- bpNodes bp
            ]
      case loadBlueprint exampleBricks (toJSON bp {bpNodes = rewritten}) of
        Left _ -> pure () :: IO ()
        Right _ -> fail "expected a lint failure"

    it "flags missing slots" $ do
      let rewired =
            [ if bnId n == "n2" then n {bnDeps = Map.delete "member" (bnDeps n)} else n
            | n <- bpNodes bp
            ]
      case loadBlueprint exampleBricks (toJSON bp {bpNodes = rewired}) of
        Left errs -> errs `shouldSatisfy` hasError "missing"
        Right _ -> fail "expected a lint failure"

    it "accumulates independent faults in one pass" $ do
      let broken =
            [ case bnId n of
                "n0" -> n {bnBrick = BrickKey "deadbeef:bogus"}
                "n2" -> n {bnDeps = Map.delete "member" (bnDeps n)}
                "n3" -> n {bnDeps = Map.insert "author" "n2" (bnDeps n)}
                _ -> n
            | n <- bpNodes bp
            ]
      case loadBlueprint exampleBricks (toJSON bp {bpNodes = broken}) of
        Left errs -> do
          errs `shouldSatisfy` hasError "unknown brick"
          errs `shouldSatisfy` hasError "deps.member: missing"
          errs `shouldSatisfy` hasError "expected UserOutput"
          length errs `shouldBe` 3
        Right _ -> fail "expected a lint failure"

    it "still reports the rest when a brick is unknown" $ do
      let broken =
            [ case bnId n of
                "n0" -> n {bnBrick = BrickKey "deadbeef:bogus"}
                "n2" -> n {bnDeps = Map.insert "admin" "n3" (bnDeps n)}
                _ -> n
            | n <- bpNodes bp
            ]
      case loadBlueprint exampleBricks (toJSON bp {bpNodes = broken}) of
        Left errs -> do
          errs `shouldSatisfy` hasError "unknown brick"
          errs `shouldSatisfy` hasError "must reference an earlier node"
          hasError "n3 deps.author" errs `shouldBe` False
          length errs `shouldBe` 2
        Right _ -> fail "expected a lint failure"

  describe "mkDeps-generated DepSpec" $ do
    it "derives slot names and type reps" $ do
      map fst (depFields (Proxy @PostDep)) `shouldBe` ["author", "team"]
      map (typeName . snd) (depFields (Proxy @TeamDep)) `shouldBe` ["UserOutput", "UserOutput"]

  describe "registerBrick" $ do
    it "rejects duplicate keys" $
      evaluate
        (registerBrick user (UserInput "" "") (registerBrick user (UserInput "" "") emptyBricks))
        `shouldThrow` anyErrorCall
