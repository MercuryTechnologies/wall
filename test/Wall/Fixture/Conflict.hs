module Wall.Fixture.Conflict (
  Conflict,
  conflictRegistry,
) where

import Wall.Fixture (Demo)
import Wall.Fixture.Colliding (Billing)
import Wall.TH

$(composeRegistry "Conflict" [''Demo, ''Billing])
