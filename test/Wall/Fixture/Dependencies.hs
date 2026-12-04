module Wall.Fixture.Dependencies (
  SoloDependencies (soloOwner),
  CrewDependencies (crewMembers),
  CrewReferences (..),
) where

import Wall.Fixture (UserOutput)
import Wall.TH

newtype SoloDependencies = SoloDependencies {soloOwner :: UserOutput}

newtype CrewDependencies = CrewDependencies {crewMembers :: [UserOutput]}

$(deriveDependencies ''SoloDependencies)
$(deriveDependencies ''CrewDependencies)
