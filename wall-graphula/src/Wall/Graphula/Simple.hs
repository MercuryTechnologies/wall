module Wall.Graphula.Simple (
  simpleGraph,
  tableRows,
) where

import Data.Aeson (Value, object, toJSON, (.=))
import Database.Persist (Key)
import Database.Persist.Sql (SqlBackend)
import Wall (Outputs)
import Wall.Graphula.Entities
import Wall.Graphula.Monad
import Wall.Graphula.Options
import Wall.Graphula.Sqlite (selectRows)

simpleGraph :: (Monad m) => GraphulaT m (Outputs (Key Enrollment))
simpleGraph = do
  school <- node buildSchool () (edit (\school -> school {schoolName = "The University"}))
  teacher <- node buildTeacher (placedReference school) mempty
  course <- node buildCourse (placedReference school, placedReference teacher) mempty
  student <- node buildStudent (placedReference school) mempty
  _ <- node buildStudent (placedReference school) mempty
  enrollment <- node buildEnrollment (placedReference student, placedReference course) mempty
  pure (placedOutput enrollment)

tableRows :: SqlBackend -> IO Value
tableRows backend = do
  schools <- selectRows @School backend
  teachers <- selectRows @Teacher backend
  courses <- selectRows @Course backend
  students <- selectRows @Student backend
  enrollments <- selectRows @Enrollment backend
  pure $
    object
      [ "school" .= toJSON schools
      , "teacher" .= toJSON teachers
      , "course" .= toJSON courses
      , "student" .= toJSON students
      , "enrollment" .= toJSON enrollments
      ]
