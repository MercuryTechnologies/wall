module Wall.RegistrySpec (spec) where

import Control.Exception (evaluate)
import Data.Aeson (toJSON)
import Data.IORef (newIORef)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Wall
import Wall.Fixture
import Wall.Fixture.Billing (collidingBricks)

spec :: Spec
spec = do
  world <- runIO (newIORef emptyWorld)
  describe "registerBrick" $ do
    it "rejects duplicate keys" $
      evaluate
        ( registerBrick
            user
            (userCapabilities world)
            (UserInput "Syd Barrett" "syd@pinkfloyd.test")
            (registerBrick user (userCapabilities world) (UserInput "Syd Barrett" "syd@pinkfloyd.test") emptyBricks)
        )
        `shouldThrow` anyErrorCall

  describe "catalogOf" $ do
    it "shows a list slot as a bracketed element type" $
      map catalogEntryDependencies (filter ((== BrickKey "band") . catalogEntryBrick) (catalogBricks (catalogOf (exampleBricks world))))
        `shouldBe` [Map.fromList [("manager", "Wall.Fixture.UserOutput"), ("members", "[Wall.Fixture.UserOutput]")]]

    it "describes each unique key by its dependency slots and example inputs" $ do
      let entries = catalogBricks (catalogOf collidingBricks)
          uniques brick = fmap catalogEntryUniques (find ((== BrickKey brick) . catalogEntryBrick) entries)
      uniques "user" `shouldBe` Just [CatalogUnique [] [toJSON ("syd@pinkfloyd.test" :: Text)]]
      uniques "invoice" `shouldBe` Just [CatalogUnique ["customer"] [toJSON (10 :: Int)]]
      uniques "billing-user" `shouldBe` Just []

    it "disambiguates same-named types from different modules" $ do
      let entries = catalogBricks (catalogOf collidingBricks)
          entry brick = find ((== BrickKey brick) . catalogEntryBrick) entries
      fmap catalogEntryOutput (entry "user") `shouldBe` Just "Wall.Fixture.UserOutput"
      fmap catalogEntryOutput (entry "billing-user") `shouldBe` Just "Wall.Fixture.Billing.UserOutput"
      fmap (Map.lookup "customer" . catalogEntryDependencies) (entry "invoice")
        `shouldBe` Just (Just "Wall.Fixture.Billing.UserOutput")
