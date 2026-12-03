module Wall.Team.InvoicingSpec (spec) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

import Wall
import Wall.Fixture.Billing

invoiceFor :: Text -> Int -> Layout InvoiceOutput
invoiceFor plan cents = layoutOf "invoice" $ do
  customerRef' <- lay billingUser (BillingUserInput plan) ()
  lay invoice (InvoiceInput cents) customerRef'

loadErrors :: Either (NonEmpty Text) a -> [Text]
loadErrors = either toList (const [])

spec :: Spec
spec = do
  describe "the invoicing team's masons" $ do
    it "creates a billing user from its plan" $
      masonBillingUser (pureInvoicing :: InvoicingMasons IO) (BillingUserInput "pro") ()
        `shouldReturn` Right (UserOutput "pro")

    it "invoices the customer it is given" $
      masonInvoice (pureInvoicing :: InvoicingMasons IO) (InvoiceInput 10) (InvoiceDependencies (UserOutput "pro"))
        `shouldReturn` Right (InvoiceOutput "pro")

  describe "the invoicing registry" $ do
    it "has no problems" $
      registryProblems invoicingRegistry `shouldBe` []

    it "runs a plan with only its own masons" $ do
      result <- runLayout invoicingRegistry (invoicingMasons pureInvoicing) (invoiceFor "pro" 10)
      fmap fst result `shouldBe` Right (InvoiceOutput "pro")

    it "rejects the same amount for the same customer when the plan loads" $ do
      let doubled = planOf' $ do
            customer' <- lay billingUser (BillingUserInput "pro") ()
            _ <- lay invoice (InvoiceInput 10) customer'
            _ <- lay invoice (InvoiceInput 10) customer'
            pure noOutput
      loadErrors (loadPlan invoicingRegistry doubled) `shouldSatisfy` any (T.isInfixOf "duplicate unique key")

    it "allows the same amount for different customers" $ do
      let separate = planOf' $ do
            first <- lay billingUser (BillingUserInput "pro") ()
            second <- lay billingUser (BillingUserInput "free") ()
            _ <- lay invoice (InvoiceInput 10) first
            _ <- lay invoice (InvoiceInput 10) second
            pure noOutput
      loadErrors (loadPlan invoicingRegistry separate) `shouldBe` []
  where
    planOf' :: (forall s. Wall s (Outputs s ())) -> Plan
    planOf' wall = layoutPlan (layoutWith "plan" wall)
