module Wall.DependenciesSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture
import Wall.TH (deriveDependencies)

data HandBandDependencies = HandBandDependencies
  { handManager :: UserOutput
  , handMembers :: [UserOutput]
  }

data HandBandReferences s = HandBandReferences
  { handManagerRef :: BrickReference s UserOutput
  , handMembersRef :: [BrickReference s UserOutput]
  }

instance HasDependencies HandBandDependencies where
  type References HandBandDependencies s = HandBandReferences s

  toDependencies (HandBandReferences manager members) =
    mkDependenciesUnchecked [("manager", bondOne manager), ("members", bondMany members)]

  dependencyReferences _ references =
    HandBandReferences <$> referenceAt "manager" references <*> referencesAt "members" references

  dependencyFields _ =
    [ ("manager", Slot SlotOne (someRep (Proxy @UserOutput)))
    , ("members", Slot SlotMany (someRep (Proxy @UserOutput)))
    ]

  buildDependencies dependencies =
    HandBandDependencies <$> fieldAt "manager" dependencies <*> fieldsAt "members" dependencies

newtype SoloDependencies = SoloDependencies {soloOwner :: UserOutput}

newtype CrewDependencies = CrewDependencies {crewMembers :: [UserOutput]}

$(deriveDependencies ''SoloDependencies)
$(deriveDependencies ''CrewDependencies)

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

  describe "single-slot derived dependencies" $ do
    let owner = unsafeReference (BrickId "b0") :: BrickReference Unscoped UserOutput
        members = [unsafeReference (BrickId "b1"), unsafeReference (BrickId "b2")]

    it "takes a single plain slot as the bare reference" $ do
      mortarTargets (toDependencies @SoloDependencies @Unscoped owner)
        `shouldBe` Map.fromList [("soloOwner", Single "b0")]
      mortarTargets . toDependencies @SoloDependencies @Unscoped
        <$> dependencyReferences (Proxy @SoloDependencies) (Map.fromList [("soloOwner", Single (BrickId "b0"))])
        `shouldBe` Right (Map.fromList [("soloOwner", Single "b0")])

    it "keeps the references record for a single list slot" $ do
      mortarTargets (toDependencies @CrewDependencies @Unscoped (CrewReferences members))
        `shouldBe` Map.fromList [("crewMembers", Course ["b1", "b2"])]
      mortarTargets . toDependencies @CrewDependencies @Unscoped
        <$> dependencyReferences
          (Proxy @CrewDependencies)
          (Map.fromList [("crewMembers", Course [BrickId "b1", BrickId "b2"])])
        `shouldBe` Right (Map.fromList [("crewMembers", Course ["b1", "b2"])])

    it "derives the slot shapes" $ do
      dependencyFields (Proxy @SoloDependencies)
        `shouldBe` [("soloOwner", Slot SlotOne (someRep (Proxy @UserOutput)))]
      dependencyFields (Proxy @CrewDependencies)
        `shouldBe` [("crewMembers", Slot SlotMany (someRep (Proxy @UserOutput)))]

  describe "dependencyReferences" $ do
    let targets =
          Map.fromList
            [ ("manager", Single (BrickId "b0"))
            , ("members", Course [BrickId "b1", BrickId "b2"])
            ]
        roundTrip :: forall d. (HasDependencies d) => Proxy d -> Either DependencyError (Map.Map Text (Bond Text))
        roundTrip proxy =
          mortarTargets . toDependencies @d @Unscoped <$> dependencyReferences proxy targets
        expected :: Either DependencyError (Map.Map Text (Bond Text))
        expected = Right (Map.fromList [("manager", Single "b0"), ("members", Course ["b1", "b2"])])

    it "inverts toDependencies for a derived instance" $
      roundTrip (Proxy @BandDependencies) `shouldBe` expected

    it "inverts toDependencies for a hand-written instance" $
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
      let manager = unsafeReference (BrickId "b0") :: BrickReference Unscoped UserOutput
          members = [unsafeReference (BrickId "b1"), unsafeReference (BrickId "b2")]
      mortarTargets (toDependencies @HandBandDependencies @Unscoped (HandBandReferences manager members))
        `shouldBe` mortarTargets (toDependencies @BandDependencies @Unscoped (BandReferences manager members))
      Map.keys (mortarTargets (toDependencies @HandBandDependencies @Unscoped (HandBandReferences manager members)))
        `shouldBe` ["manager", "members"]
