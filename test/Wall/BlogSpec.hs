module Wall.BlogSpec (spec) where

import Control.Monad.Trans.State.Strict (runState)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

import Wall
import Wall.Fixture.Blog

spec :: Spec
spec =
  describe "blog" $ do
    it "rejects an empty author name before anything runs" $
      runBlog (Store Map.empty []) (layoutWith "empty" (noOutput <$ lay author (AuthorInput "") ()))
        `shouldBe` (Left (RunLoadFailed ("b0: invalid input: author name is empty" :| [])), Store Map.empty [])

    it "rejects an author name laid twice in one plan" $ do
      let twice = layoutWith "twice" $ do
            _ <- lay author (AuthorInput "Syd Barrett") ()
            noOutput <$ lay author (AuthorInput "Syd Barrett") ()
      runBlog (Store Map.empty []) twice
        `shouldBe` ( Left (RunLoadFailed ("laid b1: duplicate unique key [\"Syd Barrett\"] (already laid b0)" :| []))
                   , Store Map.empty []
                   )

    it "rejects an author name already in the store" $ do
      let seeded = Store (Map.singleton "Syd Barrett" (AuthorId 0)) []
      case runBlog seeded (layoutWith "taken" (noOutput <$ lay author (AuthorInput "Syd Barrett") ())) of
        (Left (RunBricksFailed report), store) -> do
          runLogFailure (reportLog report)
            `shouldBe` Just (RunError "b0" (BrickKey "author") (RunCauseBrick "author name taken: Syd Barrett"))
          store `shouldBe` seeded
        (other, _) -> expectationFailure (show (fmap fst other))

    it "an author creates a post" $ do
      let published = layoutWith "published" $ do
            syd <- lay author (AuthorInput "Syd Barrett") ()
            noOutput <$ lay post (PostInput "Astronomy Domine") syd
      case runBlog (Store Map.empty []) published of
        (Right _, store) ->
          store
            `shouldBe` Store
              (Map.singleton "Syd Barrett" (AuthorId 0))
              [(AuthorId 0, PostInput "Astronomy Domine")]
        (Left failure, _) -> expectationFailure (show failure)
  where
    runBlog :: Store -> Layout () -> (Either RunFailure ((), RunReport), Store)
    runBlog store layout =
      runState (runLayout blogRegistry (blogMasons (BlogMasons authorMason postMason)) layout) store
