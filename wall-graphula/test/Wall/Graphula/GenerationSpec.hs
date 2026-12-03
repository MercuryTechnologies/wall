module Wall.Graphula.GenerationSpec (spec) where

import Data.Aeson (Value)
import Database.Persist (entityVal)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

import Wall
import Wall.Graphula
import Wall.Graphula.Support (planOf, runWall)

university :: Int -> Wall s (BrickReference s EnrollmentId)
university seed = do
  school <-
    layEdited
      (nodeBrick buildSchool)
      seed
      (\s -> s {schoolName = "The University"})
      ()
  teacher <-
    layEdited
      (nodeBrick buildTeacher)
      (seed + 1)
      (\t -> t {teacherInputName = "Kilvin"})
      school
  student <-
    layEdited
      (nodeBrick buildStudent)
      (seed + 2)
      (\p -> p {studentInputName = "Kvothe"})
      school
  course <- layGenerated (nodeBrick buildCourse) (seed + 3) (CourseReferences school teacher)
  layGenerated (nodeBrick buildEnrollment) (seed + 4) (EnrollmentReferences student course)

courseInputs :: Int -> [Value]
courseInputs seed =
  map
    laidInputs
    ( filter
        ((== BrickKey "course") . laidBrick)
        (planLaid (planOf "seeded" (noOutput <$ university seed)))
    )

spec :: Spec
spec = do
  describe "generated walls" $ do
    it "reproduces the same inputs for the same seed" $
      planOf "seeded" (noOutput <$ university 7) `shouldBe` planOf "seeded" (noOutput <$ university 7)

    it "draws different inputs for different seeds" $
      courseInputs 0 `shouldNotBe` courseInputs 5

    it "runs a generated wall, with edits applied over generated bases" $
      runWall (noOutput <$ university 0) $ \backend report -> do
        runLogFailure (reportLog report) `shouldBe` Nothing
        length (runLogRecords (reportLog report)) `shouldBe` 5
        teachers <- selectRows @Teacher backend
        map (teacherName . entityVal) teachers `shouldBe` ["Kilvin"]
        schools <- selectRows @School backend
        map (schoolName . entityVal) schools `shouldBe` ["The University"]
        courses <- selectRows @Course backend
        length courses `shouldBe` 1
