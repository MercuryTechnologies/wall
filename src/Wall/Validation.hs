-- | Applicative validation that accumulates every failure instead of stopping at the first.
module Wall.Validation (
  Validation (..),
  valid,
  check,
  failure,
  validates,
) where

import Data.List.NonEmpty (NonEmpty (..))

-- | Either a value or accumulated errors; @\<*\>@ combines the errors of both sides.
newtype Validation e a = Validation {getValidation :: Either e a}
  deriving stock (Functor, Show, Eq)

instance (Semigroup e) => Applicative (Validation e) where
  pure = Validation . Right
  Validation (Right f) <*> Validation (Right a) = Validation (Right (f a))
  Validation (Left es) <*> Validation (Left es') = Validation (Left (es <> es'))
  Validation (Left es) <*> _ = Validation (Left es)
  _ <*> Validation (Left es) = Validation (Left es)

-- | A validation with no failures.
valid :: Validation e ()
valid = Validation (Right ())

-- | Succeeds when the condition holds, otherwise fails with the given error.
check :: Bool -> e -> Validation (NonEmpty e) ()
check True _ = valid
check False e = Validation (Left (e :| []))

-- | Fails with a single error.
failure :: e -> Validation (NonEmpty e) a
failure e = Validation (Left (e :| []))

-- | Lifts an 'Either' into a validation, turning 'Left' into a single failure.
validates :: Either e a -> Validation (NonEmpty e) a
validates = \case
  Left e -> failure e
  Right a -> pure a
