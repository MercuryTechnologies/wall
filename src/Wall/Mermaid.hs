-- | Mermaid rendering of plans.
module Wall.Mermaid (
  renderMermaid,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

import Wall.Brick (BrickKey (..))
import Wall.Dependencies (Bond (..))
import Wall.Plan (Laid (..), Plan (..))

-- | Render a plan as a left-to-right flowchart with an edge from each dependency to its dependent, labelled by slot.
renderMermaid :: Plan -> Text
renderMermaid Plan {planLaid} =
  T.unlines
    ( "flowchart LR"
        : map nodeLine planLaid
          <> concatMap edgeLines planLaid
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
