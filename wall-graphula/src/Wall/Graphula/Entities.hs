{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE UndecidableInstances #-}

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
  teacherDependencies,
  CourseDependencies (..),
  courseDependencies,
  StudentDependencies (..),
  studentDependencies,
  EnrollmentDependencies (..),
  enrollmentDependencies,
  buildSchool,
  buildTeacher,
  buildCourse,
  buildStudent,
  buildEnrollment,
  entityBricks,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject)
import Data.Char (chr, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist.TH (mkMigrate, mkPersist, persistLowerCase, share, sqlSettings)
import Test.QuickCheck (Arbitrary (..), Gen, choose, listOf1)

import Wall.TH

import Wall.Graphula.Entity (EntityCapabilities)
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

newtype TeacherDependencies = TeacherDependencies
  { teacherDependenciesSchool :: SchoolId
  }

$(deriveDependencies ''TeacherDependencies)

data CourseDependencies = CourseDependencies
  { courseDependenciesSchool :: SchoolId
  , courseDependenciesTeacher :: TeacherId
  }

$(deriveDependencies ''CourseDependencies)

newtype StudentDependencies = StudentDependencies
  { studentDependenciesSchool :: SchoolId
  }

$(deriveDependencies ''StudentDependencies)

data EnrollmentDependencies = EnrollmentDependencies
  { enrollmentDependenciesStudent :: StudentId
  , enrollmentDependenciesCourse :: CourseId
  }

$(deriveDependencies ''EnrollmentDependencies)

newtype TeacherInput = TeacherInput {teacherInputName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "teacherInput" ''TeacherInput)

newtype CourseInput = CourseInput {courseInputName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "courseInput" ''CourseInput)

newtype StudentInput = StudentInput {studentInputName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "studentInput" ''StudentInput)

data EnrollmentInput = EnrollmentInput
  deriving stock (Show, Eq)

instance ToJSON EnrollmentInput where
  toJSON EnrollmentInput = object []

instance FromJSON EnrollmentInput where
  parseJSON = withObject "EnrollmentInput" (const (pure EnrollmentInput))

instance Arbitrary School where
  arbitrary = School <$> arbitraryText

buildSchool :: () -> School -> School
buildSchool = const id

instance Arbitrary TeacherInput where
  arbitrary = TeacherInput <$> arbitraryText

buildTeacher :: TeacherDependencies -> TeacherInput -> Teacher
buildTeacher TeacherDependencies {teacherDependenciesSchool} TeacherInput {teacherInputName} =
  Teacher
    { teacherSchoolId = teacherDependenciesSchool
    , teacherName = teacherInputName
    }

instance Arbitrary CourseInput where
  arbitrary = CourseInput <$> arbitraryText

buildCourse :: CourseDependencies -> CourseInput -> Course
buildCourse CourseDependencies {courseDependenciesSchool, courseDependenciesTeacher} CourseInput {courseInputName} =
  Course
    { courseSchoolId = courseDependenciesSchool
    , courseTeacherId = courseDependenciesTeacher
    , courseName = courseInputName
    }

instance Arbitrary StudentInput where
  arbitrary = StudentInput <$> arbitraryText

buildStudent :: StudentDependencies -> StudentInput -> Student
buildStudent StudentDependencies {studentDependenciesSchool} StudentInput {studentInputName} =
  Student
    { studentSchoolId = studentDependenciesSchool
    , studentName = studentInputName
    }

instance Arbitrary EnrollmentInput where
  arbitrary = pure EnrollmentInput

buildEnrollment :: EnrollmentDependencies -> EnrollmentInput -> Enrollment
buildEnrollment EnrollmentDependencies {enrollmentDependenciesStudent, enrollmentDependenciesCourse} EnrollmentInput =
  Enrollment
    { enrollmentStudentId = enrollmentDependenciesStudent
    , enrollmentCourseId = enrollmentDependenciesCourse
    }

entityBricks :: EntityCapabilities IO -> BrickRegistry
entityBricks capabilities =
  registerNode buildEnrollment capabilities
    . registerNode buildStudent capabilities
    . registerNode buildCourse capabilities
    . registerNode buildTeacher capabilities
    . registerKeyedNode buildSchool capabilities
    . registerNode buildSchool capabilities
    $ emptyBricks
