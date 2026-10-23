module Wall.Fixture.Receipt (
  ReceiptInput (..),
  ReceiptDependencies (..),
  ReceiptOutput (..),
  receipt,
  receiptMason,
) where

import Data.Aeson (ToJSON)
import Data.Text (Text)

import Wall.Fixture (UserId (..), UserOutput (..))
import Wall.TH

newtype ReceiptInput = ReceiptInput {note :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''ReceiptInput)

newtype ReceiptDependencies = ReceiptDependencies
  { customer :: UserOutput
  }

$(deriveDependencies ''ReceiptDependencies)

newtype ReceiptOutput = ReceiptOutput {receiptText :: Text}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

receipt :: Brick ReceiptInput ReceiptDependencies ReceiptOutput
receipt =
  brick "receipt"
    & description "Issue a receipt to an accounts user"
    & exampleInput (ReceiptInput "Thanks")

receiptMason :: (Monad m) => ReceiptInput -> ReceiptDependencies -> m (Either Text ReceiptOutput)
receiptMason ReceiptInput {note} ReceiptDependencies {customer = UserOutput {userId = UserId identifier}} =
  pure (Right (ReceiptOutput (note <> " " <> identifier)))
