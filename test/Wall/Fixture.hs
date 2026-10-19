module Wall.Fixture (
  user,
  team,
  post,
  UserInput (..),
  TeamInput (..),
  PostInput (..),
  TeamDependencies,
  PostDependencies,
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
  band,
  BandInput (..),
  BandDependencies,
  BandId (..),
  BandOutput (..),
  BandError (..),
  BandCapabilities (..),
  Seeded (..),
  seedTeam,
  welcome,
  seedPost,
  seedBand,
  seedBandJson,
  planOf,
  World (..),
  emptyWorld,
  userCapabilities,
  teamCapabilities,
  postCapabilities,
  bandCapabilities,
  FixtureCapabilities (..),
  fixtureCapabilities,
  exampleBricks,
) where

import Control.Monad (forM)
import Data.Aeson (ToJSON)
import Data.Aeson.TH (Options (..), defaultOptions, deriveJSON)
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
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

data UserCapabilities m = UserCapabilities
  { findUser :: UserInput -> m (Maybe UserOutput)
  , createUser :: UserInput -> m (Either UserError UserOutput)
  }

user :: Brick UserInput () UserError UserCapabilities UserOutput
user =
  Brick
    { brickKey = BrickKey "user"
    , brickDescription = "Create a user"
    , brickInputValidation = \input ->
        check (T.isInfixOf "@" (email input)) (InvalidEmail (email input))
    , brickUniqueBy = \input () -> [onInput (email input)]
    , brickBuild = \capabilities input () ->
        findUser capabilities input >>= \case
          Just existing -> pure (Right existing)
          Nothing -> createUser capabilities input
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
    , brickUniqueBy = \_ _ -> []
    , brickBuild = \capabilities input dependencies ->
        let admin = userId (teamDependenciesAdmin dependencies)
            member = userId (teamDependenciesMember dependencies)
         in if admin == member
              then pure (Left TeamNeedsTwoPeople)
              else Right <$> createTeam capabilities input admin member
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

data PostError = TitleEmpty | DuplicatePost
  deriving stock (Show, Eq, Bounded, Enum)

$(deriveJSON defaultOptions {tagSingleConstructors = True} ''PostError)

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
    , brickUniqueBy = \_ _ -> []
    , brickBuild = \capabilities input dependencies ->
        createPost
          capabilities
          input
          (userId (postDependenciesAuthor dependencies))
          (teamId (postDependenciesTeam dependencies))
    }

newtype BandId = BandId Text
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype BandInput = BandInput {bandName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''BandInput)

data BandDependencies = BandDependencies
  { bandDependenciesManager :: UserOutput
  , bandDependenciesMembers :: [UserOutput]
  }

$(deriveDependencies ''BandDependencies)

newtype BandOutput = BandOutput {bandId :: BandId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data BandError = BandHasNoMembers | BandNameEmpty
  deriving stock (Show, Eq)

$(deriveJSON defaultOptions ''BandError)

newtype BandCapabilities m = BandCapabilities
  { createBand :: BandInput -> UserId -> NonEmpty UserId -> m BandOutput
  }

band :: Brick BandInput BandDependencies BandError BandCapabilities BandOutput
band =
  Brick
    { brickKey = BrickKey "band"
    , brickDescription = "Create a band with a manager and its members"
    , brickInputValidation = \input ->
        check (bandName input /= "") BandNameEmpty
    , brickUniqueBy = \input (manager, _members) -> [onInput (bandName input) <> onDependency manager]
    , brickBuild = \capabilities input dependencies ->
        case nonEmpty (map userId (bandDependenciesMembers dependencies)) of
          Nothing -> pure (Left BandHasNoMembers)
          Just members ->
            Right
              <$> createBand
                capabilities
                input
                (userId (bandDependenciesManager dependencies))
                members
    }

data World = World
  { worldUsers :: [UserInput]
  , worldTeams :: [TeamInput]
  , worldPosts :: [PostInput]
  , worldBands :: [(BandInput, [UserId])]
  }
  deriving stock (Show, Eq)

emptyWorld :: World
emptyWorld = World [] [] [] []

userCapabilities :: IORef World -> UserCapabilities IO
userCapabilities world =
  UserCapabilities
    { findUser = \input -> do
        current <- readIORef world
        pure
          ( case break (== input) (worldUsers current) of
              (before, _ : _) -> Just (UserOutput (UserId (identifier 'u' before)))
              _ -> Nothing
          )
    , createUser = \input ->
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
            if title input `elem` map title (worldPosts current)
              then (current, Left DuplicatePost)
              else
                ( current {worldPosts = worldPosts current ++ [input]}
                , Right (PostOutput (PostId (identifier 'p' (worldPosts current))))
                )
    }

bandCapabilities :: IORef World -> BandCapabilities IO
bandCapabilities world =
  BandCapabilities
    { createBand = \input _manager members ->
        atomicModifyIORef' world $ \current ->
          ( current {worldBands = worldBands current ++ [(input, toList members)]}
          , BandOutput (BandId (identifier 'b' (worldBands current)))
          )
    }

identifier :: Char -> [a] -> Text
identifier prefix things = T.pack (prefix : show (length things))

data Seeded = Seeded
  { seededAdmin :: BrickReference UserOutput
  , seededMember :: BrickReference UserOutput
  , seededTeam :: BrickReference TeamOutput
  }

seedTeam :: Wall Seeded
seedTeam = do
  admin <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
  member <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") ()
  seeded <- lay team (TeamInput "Pink Floyd") (admin, member)
  pure Seeded {seededAdmin = admin, seededMember = member, seededTeam = seeded}

welcome :: Seeded -> Wall (BrickReference PostOutput)
welcome Seeded {..} =
  lay
    post
    (PostInput "Another Brick in the Wall, Part II" "We don't need no education")
    (seededAdmin, seededTeam)

planOf :: Text -> Wall a -> Plan
planOf name wall = layoutPlan (layoutOf name (noOutput <$ wall))

seedPost :: Wall (BrickReference PostOutput)
seedPost = seedTeam >>= welcome

seedBand :: Wall (BrickReference BandOutput)
seedBand = do
  manager <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
  members <-
    forM
      [ UserInput "Syd Barrett" "syd@pinkfloyd.test"
      , UserInput "Roger Waters" "roger@pinkfloyd.test"
      , UserInput "Richard Wright" "rick@pinkfloyd.test"
      , UserInput "Nick Mason" "nick@pinkfloyd.test"
      ]
      (\input -> lay user input ())
  lay band (BandInput "Pink Floyd") (manager, members)

seedBandJson :: ByteString
seedBandJson =
  BLC.unlines
    [ "{ \"name\": \"pink-floyd\","
    , "  \"laid\": ["
    , "    { \"id\": \"steve\", \"brick\": \"user\","
    , "      \"inputs\": { \"fullName\": \"Steve O'Rourke\", \"email\": \"steve@pinkfloyd.test\" },"
    , "      \"dependencies\": {} },"
    , "    { \"id\": \"syd\", \"brick\": \"user\","
    , "      \"inputs\": { \"fullName\": \"Syd Barrett\", \"email\": \"syd@pinkfloyd.test\" },"
    , "      \"dependencies\": {} },"
    , "    { \"id\": \"roger\", \"brick\": \"user\","
    , "      \"inputs\": { \"fullName\": \"Roger Waters\", \"email\": \"roger@pinkfloyd.test\" },"
    , "      \"dependencies\": {} },"
    , "    { \"id\": \"rick\", \"brick\": \"user\","
    , "      \"inputs\": { \"fullName\": \"Richard Wright\", \"email\": \"rick@pinkfloyd.test\" },"
    , "      \"dependencies\": {} },"
    , "    { \"id\": \"nick\", \"brick\": \"user\","
    , "      \"inputs\": { \"fullName\": \"Nick Mason\", \"email\": \"nick@pinkfloyd.test\" },"
    , "      \"dependencies\": {} },"
    , "    { \"id\": \"floyd\", \"brick\": \"band\","
    , "      \"inputs\": { \"bandName\": \"Pink Floyd\" },"
    , "      \"dependencies\": { \"manager\": \"steve\", \"members\": [\"syd\", \"roger\", \"rick\", \"nick\"] } }"
    , "  ]"
    , "}"
    ]

data FixtureCapabilities m = FixtureCapabilities
  { fixtureUsers :: UserCapabilities m
  , fixtureTeams :: TeamCapabilities m
  , fixturePosts :: PostCapabilities m
  , fixtureBands :: BandCapabilities m
  }

fixtureCapabilities :: IORef World -> FixtureCapabilities IO
fixtureCapabilities world =
  FixtureCapabilities
    { fixtureUsers = userCapabilities world
    , fixtureTeams = teamCapabilities world
    , fixturePosts = postCapabilities world
    , fixtureBands = bandCapabilities world
    }

exampleBricks :: BrickRegistry FixtureCapabilities
exampleBricks =
  registerBrick band fixtureBands (BandInput "The Tea Set")
    . registerBrick post fixturePosts (PostInput "Comfortably Numb" "Hello, is there anybody in there?")
    . registerBrick team fixtureTeams (TeamInput "Publius Enigma")
    . registerBrick user fixtureUsers (UserInput "Syd Barrett" "syd@pinkfloyd.test")
    $ emptyBricks
