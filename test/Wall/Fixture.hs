module Wall.Fixture (
  user,
  team,
  post,
  UserInput (..),
  TeamInput (..),
  PostInput (..),
  TeamDependencies,
  teamDependencies,
  PostDependencies,
  postDependencies,
  UserId (..),
  UserOutput (..),
  UserError (..),
  UserCapabilities (..),
  TeamId (..),
  TeamOutput (..),
  TeamError (..),
  TeamCapabilities (..),
  PostId (..),
  PostOutput (..),
  PostError (..),
  PostCapabilities (..),
  Seeded (..),
  seedTeam,
  welcome,
  seedPost,
  World (..),
  emptyWorld,
  userCapabilities,
  teamCapabilities,
  postCapabilities,
  exampleBricks,
) where

import Data.Aeson (ToJSON)
import Data.Aeson.TH (defaultOptions, deriveJSON)
import Data.IORef (IORef, atomicModifyIORef')
import Data.Text (Text)
import Data.Text qualified as T

import Wall.TH

newtype UserId = UserId Text
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data UserInput = UserInput
  { fullName :: Text
  , email :: Text
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''UserInput)

newtype UserOutput = UserOutput {userId :: UserId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data UserError = InvalidEmail Text | DuplicateEmail Text
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions ''UserError)

newtype UserCapabilities m = UserCapabilities
  { createUser :: UserInput -> m (Either UserError UserOutput)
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

newtype TeamId = TeamId Text
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype TeamInput = TeamInput {teamName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''TeamInput)

data TeamDependencies = TeamDependencies
  { teamDependenciesAdmin :: UserOutput
  , teamDependenciesMember :: UserOutput
  }

$(deriveDependencies ''TeamDependencies)

newtype TeamOutput = TeamOutput {teamId :: TeamId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data TeamError = TeamNeedsTwoPeople | TeamNameEmpty
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions ''TeamError)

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
        Right
          <$> createTeam
            capabilities
            input
            (userId (teamDependenciesAdmin dependencies))
            (userId (teamDependenciesMember dependencies))
    }

newtype PostId = PostId Text
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data PostInput = PostInput
  { title :: Text
  , body :: Text
  }
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''PostInput)

data PostDependencies = PostDependencies
  { postDependenciesAuthor :: UserOutput
  , postDependenciesTeam :: TeamOutput
  }

$(deriveDependencies ''PostDependencies)

newtype PostOutput = PostOutput {postId :: PostId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data PostError = TitleEmpty
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions ''PostError)

newtype PostCapabilities m = PostCapabilities
  { createPost :: PostInput -> UserId -> TeamId -> m (Either PostError PostOutput)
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

data World = World
  { worldUsers :: [UserInput]
  , worldTeams :: [TeamInput]
  , worldPosts :: [PostInput]
  }
  deriving stock (Show, Eq)

emptyWorld :: World
emptyWorld = World [] [] []

userCapabilities :: IORef World -> UserCapabilities IO
userCapabilities world =
  UserCapabilities
    { createUser = \input ->
        atomicModifyIORef' world $ \current ->
          if email input `elem` map email (worldUsers current)
            then (current, Left (DuplicateEmail (email input)))
            else
              ( current {worldUsers = worldUsers current ++ [input]}
              , Right (UserOutput (UserId (identifier 'u' (worldUsers current))))
              )
    }

teamCapabilities :: IORef World -> TeamCapabilities IO
teamCapabilities world =
  TeamCapabilities
    { createTeam = \input _admin _member ->
        atomicModifyIORef' world $ \current ->
          ( current {worldTeams = worldTeams current ++ [input]}
          , TeamOutput (TeamId (identifier 't' (worldTeams current)))
          )
    }

postCapabilities :: IORef World -> PostCapabilities IO
postCapabilities world =
  PostCapabilities
    { createPost = \input _author _team ->
        if title input == ""
          then pure (Left TitleEmpty)
          else atomicModifyIORef' world $ \current ->
            ( current {worldPosts = worldPosts current ++ [input]}
            , Right (PostOutput (PostId (identifier 'p' (worldPosts current))))
            )
    }

identifier :: Char -> [a] -> Text
identifier prefix things = T.pack (prefix : show (length things))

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

exampleBricks :: IORef World -> BrickRegistry
exampleBricks world =
  registerBrick post (postCapabilities world) (PostInput "Comfortably Numb" "Hello, is there anybody in there?")
    . registerBrick team (teamCapabilities world) (TeamInput "Publius Enigma")
    . registerBrick user (userCapabilities world) (UserInput "Syd Barrett" "syd@pinkfloyd.test")
    $ emptyBricks
