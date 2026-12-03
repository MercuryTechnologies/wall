module Wall.Fixture (
  user,
  team,
  post,
  band,
  UserInput (..),
  TeamInput (..),
  PostInput (..),
  BandInput (..),
  TeamDependencies (..),
  TeamReferences (..),
  PostDependencies (..),
  PostReferences (..),
  BandDependencies (..),
  BandReferences (..),
  UserId (..),
  UserOutput (..),
  UserError (..),
  userFailure,
  UserCapabilities (..),
  TeamId (..),
  TeamOutput (..),
  TeamError (..),
  teamFailure,
  TeamCapabilities (..),
  PostId (..),
  PostOutput (..),
  PostError (..),
  postFailure,
  PostCapabilities (..),
  BandId (..),
  BandOutput (..),
  BandError (..),
  bandFailure,
  BandCapabilities (..),
  Demo,
  DemoMasons (..),
  demoRegistry,
  demoMasons,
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
  userMason,
  teamMason,
  postMason,
  bandMason,
  worldMasons,
  worldBackend,
) where

import Control.Monad (forM)
import Data.Aeson (ToJSON (..))
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.ByteString.Lazy.Char8 qualified as LBS8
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

userFailure :: UserError -> Text
userFailure = \case
  InvalidEmail address -> "invalid email: " <> address
  DuplicateEmail address -> "email taken: " <> address

data UserCapabilities m = UserCapabilities
  { findUser :: UserInput -> m (Maybe UserOutput)
  , createUser :: UserInput -> m (Either UserError UserOutput)
  }

user :: Brick UserInput () UserOutput
user =
  brick "user"
    & description "Create a user"
    & exampleInput (UserInput "Syd Barrett" "syd@pinkfloyd.test")
    & validateInput (\input -> check (T.isInfixOf "@" (email input)) (userFailure (InvalidEmail (email input))))
    & uniqueBy (\input () -> [onInput (email input)])

userMason :: (Monad m) => UserCapabilities m -> UserInput -> () -> m (Either Text UserOutput)
userMason capabilities input () =
  findUser capabilities input >>= \case
    Just existing -> pure (Right existing)
    Nothing -> first userFailure <$> createUser capabilities input

newtype TeamId = TeamId Text
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype TeamInput = TeamInput {teamName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''TeamInput)

data TeamDependencies = TeamDependencies
  { admin :: UserOutput
  , member :: UserOutput
  }

$(deriveDependencies ''TeamDependencies)

newtype TeamOutput = TeamOutput {teamId :: TeamId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data TeamError = TeamNeedsTwoPeople | TeamNameEmpty
  deriving stock (Show, Eq)

teamFailure :: TeamError -> Text
teamFailure = \case
  TeamNeedsTwoPeople -> "a team needs an admin and a different member"
  TeamNameEmpty -> "team name is empty"

newtype TeamCapabilities m = TeamCapabilities
  { createTeam :: TeamInput -> UserId -> UserId -> m TeamOutput
  }

team :: Brick TeamInput TeamDependencies TeamOutput
team =
  brick "team"
    & description "Create a team with an admin and a member"
    & exampleInput (TeamInput "Publius Enigma")
    & validateInput (\input -> check (teamName input /= "") (teamFailure TeamNameEmpty))

teamMason :: (Monad m) => TeamCapabilities m -> TeamInput -> TeamDependencies -> m (Either Text TeamOutput)
teamMason capabilities input dependencies =
  let adminId = userId (admin dependencies)
      memberId = userId (member dependencies)
   in if adminId == memberId
        then pure (Left (teamFailure TeamNeedsTwoPeople))
        else Right <$> createTeam capabilities input adminId memberId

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
  { postAuthor :: UserOutput
  , postTeam :: TeamOutput
  }

$(deriveDependenciesWith "post" ''PostDependencies)

newtype PostOutput = PostOutput {postId :: PostId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data PostError = TitleEmpty | DuplicatePost
  deriving stock (Show, Eq, Bounded, Enum)

postFailure :: PostError -> Text
postFailure = \case
  TitleEmpty -> "title is empty"
  DuplicatePost -> "post already exists"

newtype PostCapabilities m = PostCapabilities
  { createPost :: PostInput -> UserId -> TeamId -> m (Either PostError PostOutput)
  }

post :: Brick PostInput PostDependencies PostOutput
post =
  brick "post"
    & description "Create a post by an author in a team"
    & exampleInput (PostInput "Comfortably Numb" "Hello, is there anybody in there?")
    & validateInput (\(PostInput postTitle _) -> check (postTitle /= "") (postFailure TitleEmpty))

postMason :: (Monad m) => PostCapabilities m -> PostInput -> PostDependencies -> m (Either Text PostOutput)
postMason capabilities input dependencies =
  first postFailure
    <$> createPost
      capabilities
      input
      (userId (postAuthor dependencies))
      (teamId (postTeam dependencies))

newtype BandId = BandId Text
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype BandInput = BandInput {bandName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''BandInput)

data BandDependencies = BandDependencies
  { manager :: UserOutput
  , members :: [UserOutput]
  }

$(deriveDependencies ''BandDependencies)

newtype BandOutput = BandOutput {bandId :: BandId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data BandError = BandHasNoMembers | BandNameEmpty
  deriving stock (Show, Eq)

bandFailure :: BandError -> Text
bandFailure = \case
  BandHasNoMembers -> "a band needs members"
  BandNameEmpty -> "band name is empty"

newtype BandCapabilities m = BandCapabilities
  { createBand :: BandInput -> UserId -> NonEmpty UserId -> m BandOutput
  }

band :: Brick BandInput BandDependencies BandOutput
band =
  brick "band"
    & description "Create a band with a manager and its members"
    & exampleInput (BandInput "The Tea Set")
    & validateInput (\input -> check (bandName input /= "") (bandFailure BandNameEmpty))
    & uniqueBy (\input references -> [onInput (bandName input) <> onDependency (managerRef references)])

bandMason :: (Monad m) => BandCapabilities m -> BandInput -> BandDependencies -> m (Either Text BandOutput)
bandMason capabilities input dependencies =
  case nonEmpty (map userId (members dependencies)) of
    Nothing -> pure (Left (bandFailure BandHasNoMembers))
    Just memberIds ->
      Right <$> createBand capabilities input (userId (manager dependencies)) memberIds

$(deriveRegistry "Demo" ['user, 'team, 'post, 'band])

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

worldMasons :: IORef World -> DemoMasons IO
worldMasons world =
  DemoMasons
    { masonUser = userMason (userCapabilities world)
    , masonTeam = teamMason (teamCapabilities world)
    , masonPost = postMason (postCapabilities world)
    , masonBand = bandMason (bandCapabilities world)
    }

worldBackend :: IORef World -> Backend Demo
worldBackend = ioBackend . demoMasons . worldMasons

data Seeded s = Seeded
  { seededAdmin :: BrickReference s UserOutput
  , seededMember :: BrickReference s UserOutput
  , seededTeam :: BrickReference s TeamOutput
  }

seedTeam :: Wall s (Seeded s)
seedTeam = do
  roger <- lay user (UserInput "Roger Waters" "roger@pinkfloyd.test") ()
  david <- lay user (UserInput "David Gilmour" "david@pinkfloyd.test") ()
  seeded <- lay team (TeamInput "Pink Floyd") (TeamReferences roger david)
  pure Seeded {seededAdmin = roger, seededMember = david, seededTeam = seeded}

welcome :: Seeded s -> Wall s (BrickReference s PostOutput)
welcome Seeded {seededAdmin, seededTeam} =
  lay
    post
    (PostInput "Another Brick in the Wall, Part II" "We don't need no education")
    (PostReferences {postAuthorRef = seededAdmin, postTeamRef = seededTeam})

planOf :: Text -> (forall s. Wall s (Outputs s ())) -> Plan
planOf name wall = layoutPlan (layoutWith name wall)

seedPost :: Wall s (BrickReference s PostOutput)
seedPost = seedTeam >>= welcome

seedBand :: Wall s (BrickReference s BandOutput)
seedBand = do
  steve <- lay user (UserInput "Steve O'Rourke" "steve@pinkfloyd.test") ()
  floyd <-
    forM
      [ UserInput "Syd Barrett" "syd@pinkfloyd.test"
      , UserInput "Roger Waters" "roger@pinkfloyd.test"
      , UserInput "Richard Wright" "rick@pinkfloyd.test"
      , UserInput "Nick Mason" "nick@pinkfloyd.test"
      ]
      (\input -> lay user input ())
  lay band (BandInput "Pink Floyd") (BandReferences steve floyd)

seedBandJson :: ByteString
seedBandJson =
  LBS8.unlines
    [ "{ \"formatVersion\": 1, \"name\": \"pink-floyd\","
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
