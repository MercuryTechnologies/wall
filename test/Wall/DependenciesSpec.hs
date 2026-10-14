module Wall.DependenciesSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture

data HandBandDependencies = HandBandDependencies
  { handManager :: UserOutput
  , handMembers :: [UserOutput]
  }

instance HasDependencies HandBandDependencies where
  type PositionalReference HandBandDependencies = (BrickReference UserOutput, [BrickReference UserOutput])

  positionalDependencies (manager, members) =
    mkDependenciesUnchecked [("manager", bondOne manager), ("members", bondMany members)]

  dependencyReferences _ references =
    (,) <$> referenceAt "manager" references <*> referencesAt "members" references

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

  describe "dependencyReferences" $ do
    let targets =
          Map.fromList
            [ ("manager", Single (BrickId "b0"))
            , ("members", Course [BrickId "b1", BrickId "b2"])
            ]
        roundTrip :: forall d. (HasDependencies d) => Proxy d -> Either DependencyError (Map.Map Text (Bond Text))
        roundTrip proxy =
          mortarTargets . positionalDependencies @d <$> dependencyReferences proxy targets
        expected :: Either DependencyError (Map.Map Text (Bond Text))
        expected = Right (Map.fromList [("manager", Single "b0"), ("members", Course ["b1", "b2"])])

    it "inverts positionalDependencies for a derived instance" $
      roundTrip (Proxy @BandDependencies) `shouldBe` expected

    it "inverts positionalDependencies for a hand-written instance" $
      roundTrip (Proxy @HandBandDependencies) `shouldBe` expected

    it "reports a missing slot" $
      either Just (const Nothing) (dependencyReferences (Proxy @BandDependencies) Map.empty)
        `shouldBe` Just (MissingSlot "manager")

    it "reports an arity mismatch" $
      either
        Just
        (const Nothing)
        (dependencyReferences (Proxy @BandDependencies) (Map.insert "members" (Single (BrickId "b1")) targets))
        `shouldBe` Just (SlotArityMismatch "members" SlotMany)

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
