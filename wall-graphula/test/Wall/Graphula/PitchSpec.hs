module Wall.Graphula.PitchSpec (spec) where

import Data.Aeson (Value, eitherDecode, encode, object, (.=))
import Database.Persist (entityVal)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldReturn)
import Wall
import Wall.Graphula
import Wall.Graphula.Support

roundtrip :: Plan -> Either String Plan
roundtrip = eitherDecode . encode

spec :: Spec
spec = describe "the pitch" $ do
  it "dumps fixtures.wall.json, lints it, and replays identical rows against a fresh database" $
    runGenerated 7 simpleGraph $ \backend run -> do
      original <- tableRows backend
      case roundtrip (graphulaPlan run) of
        Left problem -> expectationFailure problem
        Right fixtures -> do
          either show (const "ok") (loadPlan universityRegistry fixtures)
            `shouldBe` "ok"
          replay fixtures $ \replayed report -> do
            runLogFailure (reportLog report) `shouldBe` Nothing
            tableRows replayed `shouldReturn` original

  it "turns graphula's edit into a data file: template, splice, run" $
    runGenerated 7 simpleGraph $ \backend run -> do
      original <- tableRows backend
      let fill = object ["b1" .= object ["name" .= ("Kilvin" :: String)]] :: Value
      case spliceFill (graphulaPlan run) fill of
        Left problem -> expectationFailure (show problem)
        Right edited -> do
          edited `shouldNotBe` graphulaPlan run
          replay edited $ \replayed report -> do
            runLogFailure (reportLog report) `shouldBe` Nothing
            teachers <- selectRows @Teacher replayed
            map (teacherName . entityVal) teachers `shouldBe` ["Kilvin"]
            edits <- tableRows replayed
            edits `shouldNotBe` original
            length <$> selectRows @Student replayed `shouldReturn` 2
