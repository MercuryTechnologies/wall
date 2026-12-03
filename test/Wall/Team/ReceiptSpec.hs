module Wall.Team.ReceiptSpec (spec) where

import Control.Monad.Trans.State.Strict (runState)
import Data.Aeson (toJSON)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

import Wall
import Wall.Fixture (UserId (..), UserInput (..), UserOutput (..), user)
import Wall.Fixture.Receipt
import Wall.Fixture.ReceiptTest

greeted :: Layout ReceiptOutput
greeted = layoutOf "greeted" $ do
  syd <- lay user (UserInput "Syd Barrett" "syd@pinkfloyd.test") ()
  lay receipt (ReceiptInput "Thanks") syd

spec :: Spec
spec = do
  describe "the receipt mason" $
    it "names the customer it is given" $
      receiptMason (ReceiptInput "Thanks") (ReceiptDependencies (UserOutput (UserId "u7")))
        `shouldReturn` (Right (ReceiptOutput "Thanks u7") :: Either Text ReceiptOutput)

  describe "a receipt for another team's user" $ do
    it "needs only the two bricks in its small registry" $
      registryProblems receiptTestRegistry `shouldBe` []

    it "names the slot after the dependency field" $ do
      let entries = planLaid (layoutPlan greeted)
          receiptEntry = find ((== BrickKey "receipt") . laidBrick) entries
      fmap (Map.keys . laidDependencies) receiptEntry `shouldBe` Just ["customer"]
      fmap (fmap toJSON . Map.lookup "customer" . laidDependencies) receiptEntry
        `shouldBe` Just (Just (toJSON ("b0" :: String)))

    it "runs in IO" $ do
      result <- runLayout receiptTestRegistry (receiptTestMasons pureReceiptTest) greeted
      fmap fst result `shouldBe` Right (ReceiptOutput "Thanks syd@pinkfloyd.test")

    it "runs in State" $ do
      let (result, _) = runState (runLayout receiptTestRegistry (receiptTestMasons pureReceiptTest) greeted) ([] :: [()])
      fmap fst result `shouldBe` Right (ReceiptOutput "Thanks syd@pinkfloyd.test")
