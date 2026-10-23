{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The university demo schema with its inputs, dependencies, builders and bricks.
module Wall.Graphula.Entities (
  School (..),
  Teacher (..),
  Course (..),
  Student (..),
  Enrollment (..),
  SchoolId,
  TeacherId,
  CourseId,
  StudentId,
  EnrollmentId,
  migrateAll,
  TeacherInput (..),
  CourseInput (..),
  StudentInput (..),
  EnrollmentInput (..),
  TeacherDependencies (..),
  CourseDependencies (..),
  CourseReferences (..),
  StudentDependencies (..),
  EnrollmentDependencies (..),
  EnrollmentReferences (..),
  buildSchool,
  buildTeacher,
  buildCourse,
  buildStudent,
  buildEnrollment,
  schoolBrick,
  schoolKeyedBrick,
  teacherBrick,
  courseBrick,
  studentBrick,
  enrollmentBrick,
  University,
  UniversityMasons (..),
  universityRegistry,
  universityMasons,
  entityMasons,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject)
import Data.Char (chr, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.TH (mkMigrate, mkPersist, persistLowerCase, share, sqlSettings)
import Test.QuickCheck (Arbitrary (..), Gen, choose, listOf1)

import Wall.TH

import Wall.Graphula.Entity (EntityCapabilities, Keyed)
import Wall.Graphula.Node

share
  [mkPersist sqlSettings, mkMigrate "migrateAll"]
  [persistLowerCase|
School json
  name Text
  UniqueSchool name
  deriving Show Eq

Teacher json
  schoolId SchoolId
  name Text
  deriving Show Eq

Course json
  schoolId SchoolId
  teacherId TeacherId
  name Text
  deriving Show Eq

Student json
  schoolId SchoolId
  name Text
  deriving Show Eq

Enrollment json
  studentId StudentId
  courseId CourseId
  deriving Show Eq
|]

arbitraryText :: Gen Text
arbitraryText = T.pack <$> listOf1 (chr . (+ ord 'a') <$> choose (0, 25))

-- | The entities a teacher depends on.
newtype TeacherDependencies = TeacherDependencies
  { teacherSchool :: SchoolId
  }

$(deriveDependenciesWith "teacher" ''TeacherDependencies)

-- | The entities a course depends on.
data CourseDependencies = CourseDependencies
  { courseSchool :: SchoolId
  , courseTeacher :: TeacherId
  }

$(deriveDependenciesWith "course" ''CourseDependencies)

-- | The entities a student depends on.
newtype StudentDependencies = StudentDependencies
  { studentSchool :: SchoolId
  }

$(deriveDependenciesWith "student" ''StudentDependencies)

-- | The entities an enrollment depends on.
data EnrollmentDependencies = EnrollmentDependencies
  { enrollmentStudent :: StudentId
  , enrollmentCourse :: CourseId
  }

$(deriveDependenciesWith "enrollment" ''EnrollmentDependencies)

-- | The generated part of a teacher.
newtype TeacherInput = TeacherInput {teacherInputName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "teacherInput" ''TeacherInput)

-- | The generated part of a course.
newtype CourseInput = CourseInput {courseInputName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "courseInput" ''CourseInput)

-- | The generated part of a student.
newtype StudentInput = StudentInput {studentInputName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "studentInput" ''StudentInput)

-- | An enrollment has nothing to generate; it is only its dependencies.
data EnrollmentInput = EnrollmentInput
  deriving stock (Show, Eq)

instance ToJSON EnrollmentInput where
  toJSON EnrollmentInput = object []

instance FromJSON EnrollmentInput where
  parseJSON = withObject "EnrollmentInput" (const (pure EnrollmentInput))

instance Arbitrary School where
  arbitrary = School <$> arbitraryText

-- | A school has no dependencies, so its input is the row itself.
buildSchool :: () -> School -> School
buildSchool = const id

instance Arbitrary TeacherInput where
  arbitrary = TeacherInput <$> arbitraryText

-- | Build a teacher row from its dependencies and input.
buildTeacher :: TeacherDependencies -> TeacherInput -> Teacher
buildTeacher TeacherDependencies {teacherSchool} TeacherInput {teacherInputName} =
  Teacher
    { teacherSchoolId = teacherSchool
    , teacherName = teacherInputName
    }

instance Arbitrary CourseInput where
  arbitrary = CourseInput <$> arbitraryText

-- | Build a course row from its dependencies and input.
buildCourse :: CourseDependencies -> CourseInput -> Course
buildCourse CourseDependencies {courseSchool, courseTeacher} CourseInput {courseInputName} =
  Course
    { courseSchoolId = courseSchool
    , courseTeacherId = courseTeacher
    , courseName = courseInputName
    }

instance Arbitrary StudentInput where
  arbitrary = StudentInput <$> arbitraryText

-- | Build a student row from its dependencies and input.
buildStudent :: StudentDependencies -> StudentInput -> Student
buildStudent StudentDependencies {studentSchool} StudentInput {studentInputName} =
  Student
    { studentSchoolId = studentSchool
    , studentName = studentInputName
    }

instance Arbitrary EnrollmentInput where
  arbitrary = pure EnrollmentInput

-- | Build an enrollment row from its dependencies.
buildEnrollment :: EnrollmentDependencies -> EnrollmentInput -> Enrollment
buildEnrollment EnrollmentDependencies {enrollmentStudent, enrollmentCourse} EnrollmentInput =
  Enrollment
    { enrollmentStudentId = enrollmentStudent
    , enrollmentCourseId = enrollmentCourse
    }

-- | Brick inserting a school.
schoolBrick :: Brick School () SchoolId
schoolBrick = nodeBrick buildSchool

-- | Brick inserting a school under an explicit key.
schoolKeyedBrick :: Brick (Keyed School School) () SchoolId
schoolKeyedBrick = keyedNodeBrick buildSchool

-- | Brick inserting a teacher.
teacherBrick :: Brick TeacherInput TeacherDependencies TeacherId
teacherBrick = nodeBrick buildTeacher

-- | Brick inserting a course.
courseBrick :: Brick CourseInput CourseDependencies CourseId
courseBrick = nodeBrick buildCourse

-- | Brick inserting a student.
studentBrick :: Brick StudentInput StudentDependencies StudentId
studentBrick = nodeBrick buildStudent

-- | Brick inserting an enrollment.
enrollmentBrick :: Brick EnrollmentInput EnrollmentDependencies EnrollmentId
enrollmentBrick = nodeBrick buildEnrollment

$(deriveRegistry "University" ['schoolBrick, 'schoolKeyedBrick, 'teacherBrick, 'courseBrick, 'studentBrick, 'enrollmentBrick])

-- | Masons for every university brick, each inserting its row through the capabilities.
entityMasons :: (Monad m) => EntityCapabilities m -> Masons University m
entityMasons capabilities =
  universityMasons
    UniversityMasons
      { masonSchoolBrick = nodeMason capabilities buildSchool
      , masonSchoolKeyedBrick = keyedNodeMason capabilities buildSchool
      , masonTeacherBrick = nodeMason capabilities buildTeacher
      , masonCourseBrick = nodeMason capabilities buildCourse
      , masonStudentBrick = nodeMason capabilities buildStudent
      , masonEnrollmentBrick = nodeMason capabilities buildEnrollment
      }
