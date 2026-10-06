module Wall.DependenciesSpec (spec) where

import Data.Proxy (Proxy (..))
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  describe "deriveDependencies-generated HasDependencies" $ do
    it "derives slot names and type reps" $ do
      map fst (dependencyFields (Proxy @PostDependencies)) `shouldBe` ["author", "team"]
      map
        (typeName . snd)
        (dependencyFields (Proxy @TeamDependencies))
        `shouldBe` ["UserOutput", "UserOutput"]
