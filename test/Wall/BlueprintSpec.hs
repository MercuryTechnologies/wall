module Wall.BlueprintSpec (spec) where

import Control.Exception (evaluate)
import Data.Aeson (object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  describe "graphOf" $ do
    it "records bricks in lay order with wired dependencies" $ do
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
                       (Map.fromList [("admin", "b0"), ("member", "b1")])
                   , Laid
                       "b3"
                       (brickKey post)
                       ( object
                           [ "title" .= ("Another Brick in the Wall, Part II" :: Text)
                           , "body" .= ("We don't need no education" :: Text)
                           ]
                       )
                       (Map.fromList [("author", "b0"), ("team", "b2")])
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
