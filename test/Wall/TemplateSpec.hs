module Wall.TemplateSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  let blueprint = graphOf "the-wall" seedPost
  describe "template and splice" $ do
    it "splicing preserves the template shape" $ do
      let filled =
            object
              [ "b1" .= object ["fullName" .= ("David Jon Gilmour" :: Text)]
              , "b3" .= object ["title" .= ("Comfortably Numb" :: Text)]
              ]
      case spliceFill blueprint filled of
        Left err -> fail (T.unpack err)
        Right spliced ->
          templateShape (templateOf spliced)
            `shouldBe` templateShape (templateOf blueprint)

    it "is there anybody out there: rejects unknown brick ids in the fill" $
      spliceFill blueprint (object ["b9" .= object []]) `shouldSatisfy` isLeft

    it "rejects unknown fields in the fill" $
      spliceFill
        blueprint
        (object ["b0" .= object ["nickname" .= ("Pink" :: Text)]])
        `shouldSatisfy` isLeft
