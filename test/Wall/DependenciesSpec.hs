module Wall.DependenciesSpec (spec) where

import Data.Map.Strict qualified as Map
import Test.Hspec

import Wall
import Wall.Fixture

data HandBandDependencies = HandBandDependencies
  { handManager :: UserOutput
  , handMembers :: [UserOutput]
  }

instance HasDependencies HandBandDependencies where
  type PositionalReference HandBandDependencies = (BrickReference UserOutput, [BrickReference UserOutput])

  positionalDependencies (manager, members) =
    mkDependenciesUnchecked [("manager", bondOne manager), ("members", bondMany members)]

  dependencyFields _ =
    [ ("manager", Slot SlotOne (someRep (Proxy @UserOutput)))
    , ("members", Slot SlotMany (someRep (Proxy @UserOutput)))
    ]

  buildDependencies dependencies =
    HandBandDependencies <$> fieldAt "manager" dependencies <*> fieldsAt "members" dependencies

spec :: Spec
spec = do
  describe "deriveDependencies-generated HasDependencies" $ do
    it "derives slot names and type reps" $ do
      map fst (dependencyFields (Proxy @PostDependencies)) `shouldBe` ["author", "team"]
      map
        (typeName . slotRep . snd)
        (dependencyFields (Proxy @TeamDependencies))
        `shouldBe` ["Wall.Fixture.UserOutput", "Wall.Fixture.UserOutput"]

    it "brain damage: a list field derives a many slot over its element type" $
      dependencyFields (Proxy @BandDependencies)
        `shouldBe` [ ("manager", Slot SlotOne (someRep (Proxy @UserOutput)))
                   , ("members", Slot SlotMany (someRep (Proxy @UserOutput)))
                   ]

  describe "hand-written HasDependencies" $
    it "matches the derived instance" $ do
      dependencyFields (Proxy @HandBandDependencies)
        `shouldBe` dependencyFields (Proxy @BandDependencies)
      let manager = BrickReference (BrickId "b0")
          members = [BrickReference (BrickId "b1"), BrickReference (BrickId "b2")]
      mortarTargets (positionalDependencies @HandBandDependencies (manager, members))
        `shouldBe` mortarTargets (positionalDependencies @BandDependencies (manager, members))
      Map.keys (mortarTargets (positionalDependencies @HandBandDependencies (manager, members)))
        `shouldBe` ["manager", "members"]
