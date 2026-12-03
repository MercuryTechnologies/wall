module Wall.ComposeSpec (spec) where

import Data.IORef (newIORef)
import Test.Hspec (Spec, describe, it, shouldBe)

import Wall
import Wall.Fixture
import Wall.Fixture.Billing qualified as Billing
import Wall.Fixture.Company
import Wall.Fixture.Conflict (conflictRegistry)
import Wall.Fixture.Receipt qualified as Receipt

crossTeam :: Layout Receipt.ReceiptOutput
crossTeam = layoutOf "cross-team" $ do
  syd <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
  lay Receipt.receipt (Receipt.ReceiptInput "Thanks") syd

spec :: Spec
spec = do
  describe "composeRegistry" $ do
    it "accepts the composed registries" $ do
      registryProblems companyRegistry `shouldBe` []
      registryProblems everythingRegistry `shouldBe` []

    it "lists every team's bricks in the catalog" $
      map catalogEntryBrick (catalogBricks (catalogOf companyRegistry))
        `shouldBe` map BrickKey ["band", "billing-user", "invoice", "post", "receipt", "team", "user"]

    it "composes a composite with another registry" $
      map catalogEntryBrick (catalogBricks (catalogOf everythingRegistry))
        `shouldBe` map BrickKey ["audit", "band", "billing-user", "invoice", "post", "receipt", "team", "user"]

    it "rejects a key defined by two composed registries" $
      registryProblems conflictRegistry `shouldBe` [RegistryDuplicateKey "user"]

  describe "the composite's wiring" $ do
    it "runs a plan that crosses teams" $ do
      world <- newIORef emptyWorld
      result <- runLayout companyRegistry (companyMasons (worldCompany world)) crossTeam
      fmap fst result `shouldBe` Right (Receipt.ReceiptOutput "Thanks u0")

    it "runs through a nested composite" $ do
      world <- newIORef emptyWorld
      let masons =
            everythingMasons
              EverythingMasons
                { masonsCompany = worldCompany world
                , masonsExtras = ExtrasMasons {masonAudit = \() () -> pure (Right ())}
                }
          layout = layoutWith "nested" $ do
            _ <- lay audit () ()
            _ <- lay Billing.billingUser (Billing.BillingUserInput "pro") ()
            syd <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
            pure (output syd)
      result <- runLayout everythingRegistry masons layout
      fmap fst result `shouldBe` Right (UserOutput (UserId "u0"))
