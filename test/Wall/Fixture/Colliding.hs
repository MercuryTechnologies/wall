module Wall.Fixture.Colliding (
  Billing,
  BillingMasons (..),
  billingRegistry,
  billingMasons,
  collidingMasons,
) where

import Wall.Fixture qualified as Fixture
import Wall.Fixture.Billing (BillingUserInput (..), InvoiceDependencies (..), InvoiceInput, InvoiceOutput (..), UserOutput (..))
import Wall.Fixture.Billing qualified as Billing
import Wall.TH

$(deriveRegistry "Billing" ['Fixture.user, 'Billing.billingUser, 'Billing.invoice])

collidingMasons :: Masons Billing IO
collidingMasons =
  billingMasons
    BillingMasons
      { masonUser = \_ () -> pure (Right (Fixture.UserOutput (Fixture.UserId "u0")))
      , masonBillingUser = \(BillingUserInput billingPlan) () -> pure (Right (UserOutput billingPlan))
      , masonInvoice = \_ dependencies ->
          pure (Right (InvoiceOutput (billingUserId (customer dependencies))))
      }
