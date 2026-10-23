module Wall.Fixture.ReceiptTest (
  ReceiptTest,
  ReceiptTestMasons (..),
  receiptTestRegistry,
  receiptTestMasons,
  pureReceiptTest,
) where

import Wall.Fixture (UserId (..), UserInput (..), UserOutput (..))
import Wall.Fixture qualified as Fixture
import Wall.Fixture.Receipt qualified as Receipt
import Wall.TH

$(deriveRegistry "ReceiptTest" ['Fixture.user, 'Receipt.receipt])

pureReceiptTest :: (Monad m) => ReceiptTestMasons m
pureReceiptTest =
  ReceiptTestMasons
    { masonUser = \input () -> pure (Right (UserOutput (UserId (email input))))
    , masonReceipt = Receipt.receiptMason
    }
