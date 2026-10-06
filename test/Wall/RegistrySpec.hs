module Wall.RegistrySpec (spec) where

import Control.Exception (evaluate)
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec =
  describe "registerBrick" $ do
    it "rejects duplicate keys" $
      evaluate
        ( registerBrick
            user
            (UserInput "Syd Barrett" "syd@pinkfloyd.test")
            (registerBrick user (UserInput "Syd Barrett" "syd@pinkfloyd.test") emptyBricks)
        )
        `shouldThrow` anyErrorCall
