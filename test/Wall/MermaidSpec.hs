module Wall.MermaidSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec

import Wall
import Wall.Fixture

spec :: Spec
spec = describe "renderMermaid" $ do
  it "reproduces the prototype sketch for the seed post wall" $
    renderMermaid (graphOf "the-wall" seedPost)
      `shouldBe` T.unlines
        [ "flowchart LR"
        , "  b0[\"b0 user\"]"
        , "  b1[\"b1 user\"]"
        , "  b2[\"b2 team\"]"
        , "  b3[\"b3 post\"]"
        , "  b0 -->|admin| b2"
        , "  b1 -->|member| b2"
        , "  b0 -->|author| b3"
        , "  b2 -->|team| b3"
        ]

  it "renders an empty blueprint as a bare flowchart" $
    renderMermaid (Blueprint "empty" []) `shouldBe` "flowchart LR\n"

  it "escapes quotes and pipes in labels" $
    renderMermaid
      ( Blueprint
          "odd"
          [ Laid "b0" (BrickKey "say \"hi\"") Null Map.empty
          , Laid "b1" (BrickKey "other") Null (Map.fromList [("a|b", "b0")])
          ]
      )
      `shouldBe` T.unlines
        [ "flowchart LR"
        , "  b0[\"b0 say #quot;hi#quot;\"]"
        , "  b1[\"b1 other\"]"
        , "  b0 -->|a#124;b| b1"
        ]
