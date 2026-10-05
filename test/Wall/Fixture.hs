module Wall.Fixture (
  user,
  team,
  post,
  UserInput (..),
  TeamInput (..),
  PostInput (..),
  TeamDep,
  PostDep,
  Seeded (..),
  seedTeam,
  welcome,
  seedPost,
  exampleBricks,
) where

import Data.Aeson.TH (defaultOptions, deriveJSON)
import Data.Text (Text)
import Data.Text qualified as T

import Wall.TH

--------------------------------------------------------------------------------
-- user
--------------------------------------------------------------------------------

newtype UserId = UserId Text deriving stock (Show, Eq)

data UserInput = UserInput
  { fullName :: Text
  , email :: Text
  }

$(deriveJSON defaultOptions ''UserInput)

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
    , brickInputValidation = \inp ->
        check (T.isInfixOf "@" (email inp)) (InvalidEmail (email inp))
    , brickValidation = \_ _ -> valid
    , brickUniqueBy = \inp -> Just (UniqueKey ("email:" <> email inp))
    , brickCreate = \caps inp () -> createUser caps inp
    }

--------------------------------------------------------------------------------
-- team
--------------------------------------------------------------------------------

newtype TeamId = TeamId Text deriving stock (Show, Eq)

newtype TeamInput = TeamInput {teamName :: Text}

$(deriveJSON defaultOptions ''TeamInput)

data TeamDep = TeamDep
  { teamDepAdmin :: UserOutput
  , teamDepMember :: UserOutput
  }

$(mkDeps ''TeamDep)

newtype TeamOutput = TeamOutput {teamId :: TeamId}

data TeamError = TeamNeedsTwoPeople | TeamNameEmpty
  deriving stock (Show, Eq)

newtype TeamCapabilities m = TeamCapabilities
  { createTeam :: TeamInput -> UserId -> UserId -> m TeamOutput
  }

team :: Brick TeamInput TeamDep TeamError TeamCapabilities TeamOutput
team =
  Brick
    { brickKey = BrickKey "team"
    , brickDescription = "Create a team with an admin and a member"
    , brickInputValidation = \inp ->
        check (teamName inp /= "") TeamNameEmpty
    , brickValidation = \_ dep ->
        check
          (userId (teamDepAdmin dep) /= userId (teamDepMember dep))
          TeamNeedsTwoPeople
    , brickUniqueBy = const Nothing
    , brickCreate = \caps inp dep ->
        createTeam caps inp (userId (teamDepAdmin dep)) (userId (teamDepMember dep))
    }

--------------------------------------------------------------------------------
-- post
--------------------------------------------------------------------------------

newtype PostId = PostId Text deriving stock (Show, Eq)

data PostInput = PostInput
  { title :: Text
  , body :: Text
  }

$(deriveJSON defaultOptions ''PostInput)

data PostDep = PostDep
  { postDepAuthor :: UserOutput
  , postDepTeam :: TeamOutput
  }

$(mkDeps ''PostDep)

newtype PostOutput = PostOutput {postId :: PostId}

data PostError = TitleEmpty
  deriving stock (Show, Eq)

newtype PostCapabilities m = PostCapabilities
  { createPost :: PostInput -> UserId -> TeamId -> m PostOutput
  }

post :: Brick PostInput PostDep PostError PostCapabilities PostOutput
post =
  Brick
    { brickKey = BrickKey "post"
    , brickDescription = "Create a post by an author in a team"
    , brickInputValidation = \(PostInput t _) ->
        check (t /= "") TitleEmpty
    , brickValidation = \_ _ -> valid
    , brickUniqueBy = const Nothing
    , brickCreate = \caps inp dep ->
        createPost caps inp (userId (postDepAuthor dep)) (teamId (postDepTeam dep))
    }

--------------------------------------------------------------------------------
-- walls
--------------------------------------------------------------------------------

data Seeded = Seeded
  { seededAdmin :: NodeRef UserOutput
  , seededMember :: NodeRef UserOutput
  , seededTeam :: NodeRef TeamOutput
  }

seedTeam :: Wall Seeded
seedTeam = do
  admin <- lay user (UserInput "Ada Lovelace" "ada@acme.test") noDeps
  member <- lay user (UserInput "Grace Hopper" "grace@acme.test") noDeps
  t <- lay team (TeamInput "Analytical Engine") (teamDeps admin member)
  pure Seeded {seededAdmin = admin, seededMember = member, seededTeam = t}

welcome :: Seeded -> Wall (NodeRef PostOutput)
welcome Seeded {..} =
  lay post (PostInput "Hello" "First!") (postDeps seededAdmin seededTeam)

seedPost :: Wall (NodeRef PostOutput)
seedPost = seedTeam >>= welcome

exampleBricks :: BrickRegistry
exampleBricks =
  registerBrick post (PostInput "" "")
    . registerBrick team (TeamInput "")
    . registerBrick user (UserInput "" "")
    $ emptyBricks
