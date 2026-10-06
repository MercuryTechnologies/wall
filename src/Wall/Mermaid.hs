module Wall.Mermaid (
  renderMermaid,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

import Wall.Blueprint (Blueprint (..), Laid (..))
import Wall.Brick (BrickKey (..))
import Wall.Dependencies (Bond (..))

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
  concatMap slotEdges (Map.toList laidDependencies)
  where
    slotEdges (slot, bond) = case bond of
      Single target -> [edgeLine slot target]
      Course targets ->
        zipWith
          (\position target -> edgeLine (slot <> "[" <> T.pack (show position) <> "]") target)
          [0 :: Int ..]
          targets
    edgeLine label target =
      "  " <> target <> " -->|" <> escapeLabel label <> "| " <> laidId

escapeLabel :: Text -> Text
escapeLabel =
  T.replace "\"" "#quot;"
    . T.replace "|" "#124;"
    . T.replace "[" "#91;"
    . T.replace "]" "#93;"
