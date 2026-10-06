module Wall.DependenciesSpec (spec) where

import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  describe "deriveDependencies-generated HasDependencies" $ do
    it "derives slot names and type reps" $ do
      map fst (dependencyFields (Proxy @PostDependencies)) `shouldBe` ["author", "team"]
      map
        (typeName . slotRep . snd)
        (dependencyFields (Proxy @TeamDependencies))
        `shouldBe` ["UserOutput", "UserOutput"]

    it "brain damage: a list field derives a many slot over its element type" $
      dependencyFields (Proxy @BandDependencies)
        `shouldBe` [ ("manager", Slot SlotOne (someRep (Proxy @UserOutput)))
                   , ("members", Slot SlotMany (someRep (Proxy @UserOutput)))
                   ]
