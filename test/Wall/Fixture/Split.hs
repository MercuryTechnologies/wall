module Wall.Fixture.Split (
  adminUser,
  Split,
  SplitMasons (..),
  splitRegistry,
  splitMasons,
  recordingMasons,
) where

import Data.Text (Text)

import Wall.Fixture (UserId (..), UserInput (..), UserOutput (..))
import Wall.Fixture qualified as Fixture
import Wall.TH

adminUser :: Brick UserInput () UserOutput
adminUser =
  brick "admin-user"
    & description "Create an admin user"
    & exampleInput (UserInput "Roger Waters" "roger@pinkfloyd.test")

$(deriveRegistry "Split" ['Fixture.user, 'adminUser])

recordingMasons :: (Monad m) => (Text -> m ()) -> (Text -> m ()) -> SplitMasons m
recordingMasons noteMember noteAdmin =
  SplitMasons
    { masonUser = \input () -> Right (UserOutput (UserId (email input))) <$ noteMember (email input)
    , masonAdminUser = \input () -> Right (UserOutput (UserId (email input))) <$ noteAdmin (email input)
    }
