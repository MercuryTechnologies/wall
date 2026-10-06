module Wall.Mermaid (
  renderMermaid,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

import Wall.Blueprint (Blueprint (..), Laid (..))
import Wall.Brick (BrickKey (..))

renderMermaid :: Blueprint -> Text
renderMermaid Blueprint {blueprintLaid} =
  T.unlines
    ( "flowchart LR"
        : map nodeLine blueprintLaid
          <> concatMap edgeLines blueprintLaid
    )

nodeLine :: Laid -> Text
nodeLine Laid {laidId, laidBrick = BrickKey brickName} =
  "  " <> laidId <> "[\"" <> escapeLabel (laidId <> " " <> brickName) <> "\"]"

edgeLines :: Laid -> [Text]
edgeLines Laid {laidId, laidDependencies} =
  map edgeLine (Map.toList laidDependencies)
  where
    edgeLine (slot, target) =
      "  " <> target <> " -->|" <> escapeLabel slot <> "| " <> laidId

escapeLabel :: Text -> Text
escapeLabel = T.replace "\"" "#quot;" . T.replace "|" "#124;"
