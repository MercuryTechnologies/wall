module Wall.MermaidSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec (Spec, describe, it, shouldBe)

import Wall
import Wall.Dependencies (Bond (..))
import Wall.Fixture

spec :: Spec
spec = describe "renderMermaid" $ do
  it "reproduces the prototype sketch for the seed post wall" $
    renderMermaid (planOf "the-wall" (noOutput <$ seedPost))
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

  it "draws one indexed edge per element of a list slot" $
    renderMermaid (planOf "set-the-controls" (noOutput <$ seedBand))
      `shouldBe` T.unlines
        [ "flowchart LR"
        , "  b0[\"b0 user\"]"
        , "  b1[\"b1 user\"]"
        , "  b2[\"b2 user\"]"
        , "  b3[\"b3 user\"]"
        , "  b4[\"b4 user\"]"
        , "  b5[\"b5 band\"]"
        , "  b0 -->|manager| b5"
        , "  b1 -->|members#91;0#93;| b5"
        , "  b2 -->|members#91;1#93;| b5"
        , "  b3 -->|members#91;2#93;| b5"
        , "  b4 -->|members#91;3#93;| b5"
        ]

  it "renders an empty plan as a bare flowchart" $
    renderMermaid (Plan "empty" []) `shouldBe` "flowchart LR\n"

  it "escapes quotes and pipes in labels" $
    renderMermaid
      ( Plan
          "odd"
          [ Laid "b0" (BrickKey "say \"hi\"") Null Map.empty
          , Laid "b1" (BrickKey "other") Null (Map.fromList [("a|b", Single "b0")])
          ]
      )
      `shouldBe` T.unlines
        [ "flowchart LR"
        , "  b0[\"b0 say #quot;hi#quot;\"]"
        , "  b1[\"b1 other\"]"
        , "  b0 -->|a#124;b| b1"
        ]
