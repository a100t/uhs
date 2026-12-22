module Modules.Outcome where

import Control.Monad
import qualified Control.Monad.Fail as F
import Control.Applicative

data Outcome p a = Bad [String] (Maybe p) | Good a (Maybe p)

instance Functor (Outcome p) where
  fmap f (Good x p) = Good (f x) p
  fmap f (Bad msgs p) = Bad msgs p

instance Applicative (Outcome p) where
  pure x = Good x Nothing
  (<*>) = ap

instance Monad (Outcome p) where
  Good x p >>= k = case k x of
    Good y q -> Good y (q <|> p)
    Bad msgs q -> Bad msgs (q <|> p)
  Bad msgs p >>= k = Bad msgs p

instance F.MonadFail (Outcome p) where
  fail s = Bad [s] Nothing

instance MonadPlus (Outcome p) where
  mzero = Bad [] Nothing
  mplus x y = case x of
    Good{} -> x
    Bad xs p -> case y of
      Good z q -> Good z (q `mplus` p)
      Bad ys q -> Bad (xs ++ ys) (q `mplus` p)

instance Alternative (Outcome p) where
  empty = mzero
  (<|>) = mplus
