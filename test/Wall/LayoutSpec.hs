module Wall.LayoutSpec (spec) where

import Data.Aeson (object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe)

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture

spec :: Spec
spec = do
  describe "layoutOf" $ do
    it "records bricks in lay order with bonded dependencies" $ do
      let layout = planOf "the-wall" (noOutput <$ seedPost)
      planLaid layout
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
      let layout = planOf "set-the-controls" (noOutput <$ seedBand)
      map laidId (planLaid layout) `shouldBe` ["b0", "b1", "b2", "b3", "b4", "b5"]
      map laidDependencies (drop 5 (planLaid layout))
        `shouldBe` [ Map.fromList
                       [ ("manager", Single "b0")
                       , ("members", Course ["b1", "b2", "b3", "b4"])
                       ]
                   ]

    it "a course bond is a JSON array" $ do
      let layout = planOf "set-the-controls" (noOutput <$ seedBand)
      map toJSON (drop 5 (planLaid layout))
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
