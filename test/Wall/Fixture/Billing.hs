module Wall.Fixture.Billing (
  billingUser,
  invoice,
  BillingUserInput (..),
  InvoiceInput (..),
  InvoiceDependencies,
  UserOutput (..),
  InvoiceOutput (..),
  collidingBricks,
  collidingCapabilities,
) where

import Data.Aeson (ToJSON)
import Data.Text (Text)

import Wall.Fixture qualified as Fixture
import Wall.TH

newtype NoCapabilities m = NoCapabilities (m ())

newtype BillingUserInput = BillingUserInput {plan :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''BillingUserInput)

newtype UserOutput = UserOutput {billingUserId :: Text}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

billingUser :: Brick BillingUserInput () Text NoCapabilities UserOutput
billingUser =
  Brick
    { brickKey = BrickKey "billing-user"
    , brickDescription = "Create a billing user"
    , brickInputValidation = const valid
    , brickUniqueBy = \_ _ -> []
    , brickBuild = \_ (BillingUserInput billingPlan) () -> pure (Right (UserOutput billingPlan))
    }

newtype InvoiceInput = InvoiceInput {amount :: Int}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''InvoiceInput)

newtype InvoiceDependencies = InvoiceDependencies
  { invoiceDependenciesCustomer :: UserOutput
  }

$(deriveDependencies ''InvoiceDependencies)

newtype InvoiceOutput = InvoiceOutput {invoiceId :: Text}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

invoice :: Brick InvoiceInput InvoiceDependencies Text NoCapabilities InvoiceOutput
invoice =
  Brick
    { brickKey = BrickKey "invoice"
    , brickDescription = "Create an invoice for a billing user"
    , brickInputValidation = const valid
    , brickUniqueBy = \input customer -> [onInput (amount input) <> onDependency customer]
    , brickBuild = \_ _ dependencies ->
        pure (Right (InvoiceOutput (billingUserId (invoiceDependenciesCustomer dependencies))))
    }

collidingCapabilities :: Fixture.UserCapabilities IO
collidingCapabilities =
  Fixture.UserCapabilities
    { Fixture.findUser = const (pure Nothing)
    , Fixture.createUser = const (pure (Right (Fixture.UserOutput (Fixture.UserId "u0"))))
    }

collidingBricks :: BrickRegistry Fixture.UserCapabilities
collidingBricks =
  registerBrick invoice (\_ -> NoCapabilities (pure ())) (InvoiceInput 10)
    . registerBrick billingUser (\_ -> NoCapabilities (pure ())) (BillingUserInput "pro")
    . registerBrick Fixture.user id (Fixture.UserInput "Syd Barrett" "syd@pinkfloyd.test")
    $ emptyBricks
