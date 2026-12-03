module Wall.RegistrySpec (spec) where

import Data.Aeson (object, toJSON)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

import Wall
import Wall.Fixture
import Wall.Fixture.Colliding (billingRegistry)

undescribed :: Brick UserInput () UserOutput
undescribed = brick "undescribed"

blank :: Brick UserInput () UserOutput
blank = brick "blank" & description "   "

spec :: Spec
spec = do
  describe "registryProblems" $ do
    it "accepts a registry derived from described bricks with unique keys" $
      registryProblems demoRegistry `shouldBe` []

    it "rejects duplicate keys" $
      registryProblems (mkRegistry [someBrick user, someBrick user] :: Registry Demo)
        `shouldBe` [RegistryDuplicateKey "user"]

    it "rejects a brick without a description" $
      registryProblems (mkRegistry [someBrick undescribed] :: Registry Demo)
        `shouldBe` [RegistryMissingDescription "undescribed"]

    it "rejects a blank description" $
      registryProblems (mkRegistry [someBrick blank] :: Registry Demo)
        `shouldBe` [RegistryMissingDescription "blank"]

    it "refuses to load any plan against an invalid registry" $
      case loadPlan (mkRegistry [someBrick undescribed] :: Registry Demo) (planOf "none" (pure noOutput)) of
        Left errors -> errors `shouldBe` "brick undescribed: missing description" :| []
        Right _ -> expectationFailure "expected the registry to be rejected"

  describe "catalogOf" $ do
    it "shows a list slot as a bracketed element type" $
      map catalogEntryDependencies (filter ((== BrickKey "band") . catalogEntryBrick) (catalogBricks (catalogOf demoRegistry)))
        `shouldBe` [Map.fromList [("manager", "Wall.Fixture.UserOutput"), ("members", "[Wall.Fixture.UserOutput]")]]

    it "lists every brick in key order" $
      map catalogEntryBrick (catalogBricks (catalogOf demoRegistry))
        `shouldBe` map BrickKey ["band", "post", "team", "user"]

    it "prints an empty input skeleton for a brick without an example" $
      map catalogEntryInput (catalogBricks (catalogOf (mkRegistry [someBrick undescribed] :: Registry Demo)))
        `shouldBe` [object []]

    it "describes each unique key by its dependency slots and example inputs" $ do
      let entries = catalogBricks (catalogOf billingRegistry)
          uniques brick = fmap catalogEntryUniques (find ((== BrickKey brick) . catalogEntryBrick) entries)
      uniques "user" `shouldBe` Just [CatalogUnique [] [toJSON ("syd@pinkfloyd.test" :: Text)]]
      uniques "invoice" `shouldBe` Just [CatalogUnique ["customer"] [toJSON (10 :: Int)]]
      uniques "billing-user" `shouldBe` Just []

    it "disambiguates same-named types from different modules" $ do
      let entries = catalogBricks (catalogOf billingRegistry)
          entry brick = find ((== BrickKey brick) . catalogEntryBrick) entries
      fmap catalogEntryOutput (entry "user") `shouldBe` Just "Wall.Fixture.UserOutput"
      fmap catalogEntryOutput (entry "billing-user") `shouldBe` Just "Wall.Fixture.Billing.UserOutput"
      fmap (Map.lookup "customer" . catalogEntryDependencies) (entry "invoice")
        `shouldBe` Just (Just "Wall.Fixture.Billing.UserOutput")
