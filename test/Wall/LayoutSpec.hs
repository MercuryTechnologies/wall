module Wall.LayoutSpec (spec) where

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
      let layout = graphOf "the-wall" seedPost
      layoutLaid layout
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
      let layout = graphOf "set-the-controls" seedBand
      map laidId (layoutLaid layout) `shouldBe` ["b0", "b1", "b2", "b3", "b4", "b5"]
      map laidDependencies (drop 5 (layoutLaid layout))
        `shouldBe` [ Map.fromList
                       [ ("manager", Single "b0")
                       , ("members", Course ["b1", "b2", "b3", "b4"])
                       ]
                   ]

    it "a course bond is a JSON array" $ do
      let layout = graphOf "set-the-controls" seedBand
      map toJSON (drop 5 (layoutLaid layout))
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
      let layout = graphOf "in-the-flesh" $ do
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            pure ()
      length (layoutLaid layout) `shouldBe` 1

    it "goodbye blue sky: ensure errors on conflicting inputs with the same unique key" $ do
      let layout = graphOf "goodbye-blue-sky" $ do
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            _ <- ensure user (UserInput "Syd Barrett" "roger@pinkfloyd.test") ()
            pure ()
      evaluate (length (layoutLaid layout)) `shouldThrow` anyErrorCall

    it "one of my turns: distinct unique keys create distinct bricks" $ do
      let layout = graphOf "one-of-my-turns" $ do
            _ <- ensure user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
            _ <- ensure user (UserInput "David Gilmour" "david@pinkfloyd.test") ()
            pure ()
      length (layoutLaid layout) `shouldBe` 2

    it "ensure reuses a brick when the input and the dependencies match" $ do
      let layout = graphOf "same-manager" $ do
            manager <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            _ <- ensure band (BandInput "Pink Floyd") (manager, [])
            _ <- ensure band (BandInput "Pink Floyd") (manager, [])
            pure ()
      map laidId (layoutLaid layout) `shouldBe` ["b0", "b1"]

    it "ensure lays a distinct brick when only a dependency differs" $ do
      let layout = graphOf "other-manager" $ do
            steve <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            bob <- lay user (UserInput "Bob Klose" "bob@pinkfloyd.test") ()
            _ <- ensure band (BandInput "Pink Floyd") (steve, [])
            _ <- ensure band (BandInput "Pink Floyd") (bob, [])
            pure ()
      map laidId (layoutLaid layout) `shouldBe` ["b0", "b1", "b2", "b3"]

    it "ensure errors when some unique keys match an earlier brick and others do not" $ do
      let strict =
            band
              { brickUniqueBy = \input (manager, _members) ->
                  [onInput (bandName input) <> onDependency manager, onInput (bandName input)]
              }
          layout = graphOf "partial" $ do
            steve <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
            bob <- lay user (UserInput "Bob Klose" "bob@pinkfloyd.test") ()
            _ <- ensure strict (BandInput "Pink Floyd") (steve, [])
            _ <- ensure strict (BandInput "Pink Floyd") (bob, [])
            pure ()
      evaluate (length (layoutLaid layout)) `shouldThrow` anyErrorCall
