module Wall.Fixture.Blog (
  author,
  post,
  AuthorId (..),
  AuthorInput (..),
  AuthorOutput (..),
  PostId (..),
  PostInput (..),
  PostDependencies (..),
  PostOutput (..),
  Store (..),
  Blog,
  BlogMasons (..),
  blogRegistry,
  blogMasons,
  authorMason,
  postMason,
) where

import Control.Monad.Trans.State.Strict (State, state)
import Data.Aeson (ToJSON (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

import Wall.TH

newtype AuthorId = AuthorId Int
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype AuthorInput = AuthorInput {authorName :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''AuthorInput)

newtype AuthorOutput = AuthorOutput {authorId :: AuthorId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype PostId = PostId Int
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

newtype PostInput = PostInput {title :: Text}
  deriving stock (Show, Eq)

$(deriveJsonWith "" ''PostInput)

newtype PostDependencies = PostDependencies {postAuthor :: AuthorOutput}

$(deriveDependenciesWith "post" ''PostDependencies)

newtype PostOutput = PostOutput {postId :: PostId}
  deriving stock (Show, Eq)
  deriving newtype (ToJSON)

data Store = Store
  { storeAuthors :: Map Text AuthorId
  , storePosts :: [(AuthorId, PostInput)]
  }
  deriving stock (Show, Eq)

author :: Brick AuthorInput () AuthorOutput
author =
  brick "author"
    & description "Create an author with a unique name"
    & validateInput (\input -> check (not (T.null (authorName input))) "author name is empty")
    & uniqueBy (\input () -> [onInput (authorName input)])

post :: Brick PostInput PostDependencies PostOutput
post =
  brick "post"
    & description "Create a post by an author"

authorMason :: AuthorInput -> () -> State Store (Either Text AuthorOutput)
authorMason (AuthorInput name) () =
  state $ \store@Store {storeAuthors} ->
    if Map.member name storeAuthors
      then (Left ("author name taken: " <> name), store)
      else
        let created = AuthorId (Map.size storeAuthors)
         in ( Right (AuthorOutput created)
            , store {storeAuthors = Map.insert name created storeAuthors}
            )

postMason :: PostInput -> PostDependencies -> State Store (Either Text PostOutput)
postMason input (PostDependencies (AuthorOutput author)) =
  state $ \store@Store {storePosts} ->
    ( Right (PostOutput (PostId (length storePosts)))
    , store {storePosts = storePosts ++ [(author, input)]}
    )

$(deriveRegistry "Blog" ['author, 'post])
