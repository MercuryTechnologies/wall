module Wall.Graphula.Simple (
  simpleGraph,
  tableRows,
) where

import Data.Aeson (Value, object, toJSON, (.=))
import Database.Persist.Sql (SqlBackend)
import Wall (noDependencies)
import Wall.Graphula.Entities
import Wall.Graphula.Monad
import Wall.Graphula.Options
import Wall.Graphula.Sqlite (selectRows)

simpleGraph :: (Monad m) => GraphulaT m (Placed Enrollment)
simpleGraph = do
  school <- node buildSchool noDependencies (edit (\school -> school {schoolName = "The University"}))
  teacher <- node buildTeacher (teacherDependencies (placedRef school)) mempty
  course <- node buildCourse (courseDependencies (placedRef school) (placedRef teacher)) mempty
  student <- node buildStudent (studentDependencies (placedRef school)) mempty
  _ <- node buildStudent (studentDependencies (placedRef school)) mempty
  node buildEnrollment (enrollmentDependencies (placedRef student) (placedRef course)) mempty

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
