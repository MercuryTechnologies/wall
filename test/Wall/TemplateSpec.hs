module Wall.TemplateSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

import Wall
import Wall.Fixture

spec :: Spec
spec = do
  let layout = planOf "the-wall" (noOutput <$ seedPost)
  describe "template and splice" $ do
    it "splicing preserves the template shape" $ do
      let filled =
            object
              [ "b1" .= object ["fullName" .= ("David Jon Gilmour" :: Text)]
              , "b3" .= object ["title" .= ("Comfortably Numb" :: Text)]
              ]
      case spliceFill layout filled of
        Left err -> fail (T.unpack err)
        Right spliced ->
          templateShape (templateOf spliced)
            `shouldBe` templateShape (templateOf layout)

    it "is there anybody out there: rejects unknown brick ids in the fill" $
      spliceFill layout (object ["b9" .= object []]) `shouldSatisfy` isLeft

    it "rejects unknown fields in the fill" $
      spliceFill
        layout
        (object ["b0" .= object ["nickname" .= ("Pink" :: Text)]])
        `shouldSatisfy` isLeft
