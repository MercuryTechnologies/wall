module Wall.RegistrySpec (spec) where

import Control.Exception (evaluate)
import Data.IORef (newIORef)
import Data.Map.Strict qualified as Map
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

  describe "catalogOf" $
    it "shows a list slot as a bracketed element type" $
      map catalogEntryDependencies (filter ((== BrickKey "band") . catalogEntryBrick) (catalogBricks (catalogOf (exampleBricks world))))
        `shouldBe` [Map.fromList [("manager", "UserOutput"), ("members", "[UserOutput]")]]
