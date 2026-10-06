module Wall.Fixture (
  user,
  team,
  post,
  UserInput (..),
  TeamInput (..),
  PostInput (..),
  TeamDependencies,
  PostDependencies,
  Seeded (..),
  seedTeam,
  welcome,
  seedPost,
  exampleBricks,
) where

import Data.Text (Text)
import Data.Text qualified as T

import Wall.TH

newtype UserId = UserId Text deriving stock (Show, Eq)

data UserInput = UserInput
  { fullName :: Text
  , email :: Text
  }

$(deriveJsonWith "" ''UserInput)

newtype UserOutput = UserOutput {userId :: UserId}

data UserError = InvalidEmail Text | DuplicateEmail Text
  deriving stock (Show, Eq)

data UserCapabilities m = UserCapabilities
  { createUser :: UserInput -> m UserOutput
  , readUser :: UserId -> m UserInput
  }

user :: Brick UserInput () UserError UserCapabilities UserOutput
user =
  Brick
    { brickKey = BrickKey "user"
    , brickDescription = "Create a user"
    , brickInputValidation = \input ->
        check (T.isInfixOf "@" (email input)) (InvalidEmail (email input))
    , brickValidation = \_ _ -> valid
    , brickUniqueBy = \input -> Just (UniqueKey ("email:" <> email input))
    , brickBuild = \capabilities input () -> createUser capabilities input
    }

newtype TeamId = TeamId Text deriving stock (Show, Eq)

newtype TeamInput = TeamInput {teamName :: Text}

$(deriveJsonWith "" ''TeamInput)

data TeamDependencies = TeamDependencies
  { teamDependenciesAdmin :: UserOutput
  , teamDependenciesMember :: UserOutput
  }

$(deriveDependencies ''TeamDependencies)

newtype TeamOutput = TeamOutput {teamId :: TeamId}

data TeamError = TeamNeedsTwoPeople | TeamNameEmpty
  deriving stock (Show, Eq)

newtype TeamCapabilities m = TeamCapabilities
  { createTeam :: TeamInput -> UserId -> UserId -> m TeamOutput
  }

team :: Brick TeamInput TeamDependencies TeamError TeamCapabilities TeamOutput
team =
  Brick
    { brickKey = BrickKey "team"
    , brickDescription = "Create a team with an admin and a member"
    , brickInputValidation = \input ->
        check (teamName input /= "") TeamNameEmpty
    , brickValidation = \_ dependencies ->
        check
          (userId (teamDependenciesAdmin dependencies) /= userId (teamDependenciesMember dependencies))
          TeamNeedsTwoPeople
    , brickUniqueBy = const Nothing
    , brickBuild = \capabilities input dependencies ->
        createTeam
          capabilities
          input
          (userId (teamDependenciesAdmin dependencies))
          (userId (teamDependenciesMember dependencies))
    }

newtype PostId = PostId Text deriving stock (Show, Eq)

data PostInput = PostInput
  { title :: Text
  , body :: Text
  }

$(deriveJsonWith "" ''PostInput)

data PostDependencies = PostDependencies
  { postDependenciesAuthor :: UserOutput
  , postDependenciesTeam :: TeamOutput
  }

$(deriveDependencies ''PostDependencies)

newtype PostOutput = PostOutput {postId :: PostId}

data PostError = TitleEmpty
  deriving stock (Show, Eq)

newtype PostCapabilities m = PostCapabilities
  { createPost :: PostInput -> UserId -> TeamId -> m PostOutput
  }

post :: Brick PostInput PostDependencies PostError PostCapabilities PostOutput
post =
  Brick
    { brickKey = BrickKey "post"
    , brickDescription = "Create a post by an author in a team"
    , brickInputValidation = \(PostInput postTitle _) ->
        check (postTitle /= "") TitleEmpty
    , brickValidation = \_ _ -> valid
    , brickUniqueBy = const Nothing
    , brickBuild = \capabilities input dependencies ->
        createPost
          capabilities
          input
          (userId (postDependenciesAuthor dependencies))
          (teamId (postDependenciesTeam dependencies))
    }

data Seeded = Seeded
  { seededAdmin :: BrickRef UserOutput
  , seededMember :: BrickRef UserOutput
  , seededTeam :: BrickRef TeamOutput
  }

seedTeam :: Wall Seeded
seedTeam = do
  admin <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") noDependencies
  member <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") noDependencies
  seeded <- lay team (TeamInput "Pink Floyd") (teamDependencies admin member)
  pure Seeded {seededAdmin = admin, seededMember = member, seededTeam = seeded}

welcome :: Seeded -> Wall (BrickRef PostOutput)
welcome Seeded {..} =
  lay
    post
    (PostInput "Another Brick in the Wall, Part II" "We don't need no education")
    (postDependencies seededAdmin seededTeam)

seedPost :: Wall (BrickRef PostOutput)
seedPost = seedTeam >>= welcome

exampleBricks :: BrickRegistry
exampleBricks =
  registerBrick post (PostInput "Comfortably Numb" "Hello, is there anybody in there?")
    . registerBrick team (TeamInput "Publius Enigma")
    . registerBrick user (UserInput "Syd Barrett" "syd@pinkfloyd.test")
    $ emptyBricks
