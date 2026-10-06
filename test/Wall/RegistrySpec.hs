module Wall.RegistrySpec (spec) where

import Control.Exception (evaluate)
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec =
  describe "registerMold" $ do
    it "rejects duplicate keys" $
      evaluate
        ( registerMold
            user
            (UserInput "Syd Barrett" "syd@pinkfloyd.test")
            (registerMold user (UserInput "Syd Barrett" "syd@pinkfloyd.test") emptyMolds)
        )
        `shouldThrow` anyErrorCall
