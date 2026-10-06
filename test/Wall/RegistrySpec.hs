module Wall.RegistrySpec (spec) where

import Control.Exception (evaluate)
import Data.IORef (newIORef)
import Test.Hspec

import Wall
import Wall.Fixture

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
