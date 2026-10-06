module Wall.BlueprintSpec (spec) where

import Control.Exception (evaluate)
import Data.Aeson (object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture

spec :: Spec
spec = do
  describe "graphOf" $ do
    it "records bricks in lay order with bonded dependencies" $ do
      let blueprint = graphOf "the-wall" seedPost
      blueprintLaid blueprint
        `shouldBe` [ Laid
                       "b0"
                       (brickKey user)
                       (object ["fullName" .= ("Roger Waters" :: Text), "email" .= ("roger@pinkfloyd.test" :: Text)])
                       Map.empty
                   , Laid
                       "b1"
                       (brickKey user)
                       (object ["fullName" .= ("David Gilmour" :: Text), "email" .= ("david@pinkfloyd.test" :: Text)])
                       Map.empty
                   , Laid
                       "b2"
                       (brickKey team)
                       (object ["teamName" .= ("Pink Floyd" :: Text)])
                       (Map.fromList [("admin", Single "b0"), ("member", Single "b1")])
                   , Laid
                       "b3"
                       (brickKey post)
                       ( object
                           [ "title" .= ("Another Brick in the Wall, Part II" :: Text)
                           , "body" .= ("We don't need no education" :: Text)
                           ]
                       )
                       (Map.fromList [("author", Single "b0"), ("team", Single "b2")])
                   ]

    it "set the controls: forM unrolls into flat laid bricks and a list slot bonds them all as a course" $ do
      let blueprint = graphOf "set-the-controls" seedBand
      map laidId (blueprintLaid blueprint) `shouldBe` ["b0", "b1", "b2", "b3", "b4", "b5"]
      map laidDependencies (drop 5 (blueprintLaid blueprint))
        `shouldBe` [ Map.fromList
                       [ ("manager", Single "b0")
                       , ("members", Course ["b1", "b2", "b3", "b4"])
                       ]
                   ]

    it "a course bond is a JSON array" $ do
      let blueprint = graphOf "set-the-controls" seedBand
      map toJSON (drop 5 (blueprintLaid blueprint))
        `shouldBe` [ object
                       [ "id" .= ("b5" :: Text)
                       , "brick" .= ("band" :: Text)
                       , "inputs" .= object ["bandName" .= ("Pink Floyd" :: Text)]
                       , "dependencies"
                           .= object
                             [ "manager" .= ("b0" :: Text)
                             , "members" .= (["b1", "b2", "b3", "b4"] :: [Text])
                             ]
                       ]
                   ]

    it "in the flesh: ensure dedupes identical inputs by uniqueBy" $ do
      let blueprint = graphOf "in-the-flesh" $ do
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            pure ()
      length (blueprintLaid blueprint) `shouldBe` 1

    it "goodbye blue sky: ensure errors on conflicting inputs with the same unique key" $ do
      let blueprint = graphOf "goodbye-blue-sky" $ do
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            _ <- ensure user (UserInput "Syd Barrett" "roger@pinkfloyd.test") noDependencies
            pure ()
      evaluate (length (blueprintLaid blueprint)) `shouldThrow` anyErrorCall

    it "one of my turns: distinct unique keys create distinct bricks" $ do
      let blueprint = graphOf "one-of-my-turns" $ do
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
            _ <- ensure user (UserInput "David Gilmour" "david@pinkfloyd.test") noDependencies
            pure ()
      length (blueprintLaid blueprint) `shouldBe` 2
