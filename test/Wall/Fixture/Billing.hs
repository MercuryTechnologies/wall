module Wall.Fixture.Billing (
  billingUser,
  invoice,
  BillingUserInput (..),
  InvoiceInput (..),
  InvoiceDependencies (..),
  UserOutput (..),
  InvoiceOutput (..),
  Invoicing,
  InvoicingMasons (..),
  invoicingRegistry,
  invoicingMasons,
  pureInvoicing,
) where

import Data.Aeson (ToJSON)
import Data.Text (Text)

import Wall.Fixture.Receipt qualified as Receipt
import Wall.TH

newtype BillingUserInput = BillingUserInput {plan :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''BillingUserInput)

newtype UserOutput = UserOutput {billingUserId :: Text}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

billingUser :: Brick BillingUserInput () UserOutput
billingUser =
  brick "billing-user"
    & description "Create a billing user"
    & exampleInput (BillingUserInput "pro")

newtype InvoiceInput = InvoiceInput {amount :: Int}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''InvoiceInput)

newtype InvoiceDependencies = InvoiceDependencies
  { customer :: UserOutput
  }

$(deriveDependencies ''InvoiceDependencies)

newtype InvoiceOutput = InvoiceOutput {invoiceId :: Text}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

invoice :: Brick InvoiceInput InvoiceDependencies InvoiceOutput
invoice =
  brick "invoice"
    & description "Create an invoice for a billing user"
    & exampleInput (InvoiceInput 10)
    & uniqueBy (\input references -> [onInput (amount input) <> onDependency references])

$(deriveRegistry "Invoicing" ['billingUser, 'invoice, 'Receipt.receipt])

pureInvoicing :: (Monad m) => InvoicingMasons m
pureInvoicing =
  InvoicingMasons
    { masonBillingUser = \(BillingUserInput billingPlan) () -> pure (Right (UserOutput billingPlan))
    , masonInvoice = \_ dependencies ->
        pure (Right (InvoiceOutput (billingUserId (customer dependencies))))
    , masonReceipt = Receipt.receiptMason
    }
