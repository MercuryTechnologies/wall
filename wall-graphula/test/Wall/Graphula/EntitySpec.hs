module Wall.Graphula.EntitySpec (spec) where

import Data.Aeson (object, (.=))
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Database.Persist (entityVal)
import Database.Persist.Sql (toSqlKey)
import Test.Hspec

import Wall
import Wall.Graphula
import Wall.Graphula.Support (runWall)

university :: Wall (BrickReference EnrollmentId)
university = do
  school <- lay (nodeBrick buildSchool) (School "The University") ()
  teacher <- lay (nodeBrick buildTeacher) (TeacherInput "Kilvin") school
  course <-
    lay
      (nodeBrick buildCourse)
      (CourseInput "Artificery")
      (school, teacher)
  student <- lay (nodeBrick buildStudent) (StudentInput "Kvothe") school
  lay (nodeBrick buildEnrollment) EnrollmentInput (student, course)

keyedTwice :: Wall (BrickReference SchoolId)
keyedTwice = do
  _ <- lay (keyedNodeBrick buildSchool) (Keyed (toSqlKey 7) (School "The Arcanum")) ()
  lay (keyedNodeBrick buildSchool) (Keyed (toSqlKey 7) (School "The Medica")) ()

keyedIdentical :: Wall (BrickReference SchoolId)
keyedIdentical = do
  _ <- lay (keyedNodeBrick buildSchool) (Keyed (toSqlKey 7) (School "The Arcanum")) ()
  lay (keyedNodeBrick buildSchool) (Keyed (toSqlKey 7) (School "The Arcanum")) ()

twoSchools :: Wall (BrickReference SchoolId)
twoSchools = do
  _ <- lay (nodeBrick buildSchool) (School "The Archives") ()
  lay (nodeBrick buildSchool) (School "The Archives") ()

spec :: Spec
spec = do
  describe "entity bricks" $ do
    it "registers a default brick per entity and a keyed School" $
      withSqliteCapabilities migrateAll $ \_ capabilities ->
        map catalogEntryBrick (catalogBricks (catalogOf (entityBricks capabilities)))
          `shouldBe` map
            BrickKey
            ["course", "enrollment", "school", "school-keyed", "student", "teacher"]

    it "renders key-typed slots and outputs unambiguously" $
      withSqliteCapabilities migrateAll $ \_ capabilities -> do
        let entries = catalogBricks (catalogOf (entityBricks capabilities))
            entry brick = find ((== brick) . catalogEntryBrick) entries
        fmap (Map.lookup "school" . catalogEntryDependencies) (entry (BrickKey "teacher"))
          `shouldBe` Just (Just "Database.Persist.Class.PersistEntity.Key Wall.Graphula.Entities.School")
        fmap catalogEntryOutput (entry (BrickKey "teacher"))
          `shouldBe` Just "Database.Persist.Class.PersistEntity.Key Wall.Graphula.Entities.Teacher"

    it "keeps foreign keys out of a brick's inputs" $ do
      let laidTeacher = find ((== BrickKey "teacher") . laidBrick) (layoutLaid (graphOf "test" university))
      fmap laidInputs laidTeacher `shouldBe` Just (object ["name" .= ("Kilvin" :: Text)])
      fmap (Map.keys . laidDependencies) laidTeacher `shouldBe` Just ["school"]

    it "lays the school graph into sqlite" $
      runWall university $ \backend report -> do
        runLogFailure (reportLog report) `shouldBe` Nothing
        length (runLogRecords (reportLog report)) `shouldBe` 5
        schools <- selectRows @School backend
        map (schoolName . entityVal) schools `shouldBe` ["The University"]
        enrollments <- selectRows @Enrollment backend
        length enrollments `shouldBe` 1

    it "fails a keyed brick whose key is taken" $
      runWall keyedTwice $ \backend report -> do
        fmap runErrorBrick (runLogFailure (reportLog report)) `shouldBe` Just (BrickKey "school-keyed")
        map (schoolName . entityVal) <$> selectRows @School backend `shouldReturn` ["The Arcanum"]

    it "reuses a keyed entity when the same value is laid under the same key" $
      runWall keyedIdentical $ \backend report -> do
        runLogFailure (reportLog report) `shouldBe` Nothing
        map (schoolName . entityVal) <$> selectRows @School backend `shouldReturn` ["The Arcanum"]

    it "fails a brick that violates a unique constraint" $
      runWall twoSchools $ \_ report ->
        fmap runErrorId (runLogFailure (reportLog report)) `shouldBe` Just "b1"
