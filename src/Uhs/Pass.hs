-- A compiler pass threads its own state and stops at the first diagnostic.
-- Keeping failure outside (a,s) also lets parser alternatives retry from
-- the original input without a separate rollback operation.
module Uhs.Pass (Pass(..), abort, inspect, modify) where

newtype Pass s a = Pass { runPass :: s -> Either String (a,s) }

instance Functor (Pass s) where
  fmap f (Pass p) = Pass (\s -> case p s of
    Left e -> Left e
    Right (x,s') -> Right (f x,s'))

instance Applicative (Pass s) where
  pure x = Pass (\s -> Right (x,s))
  pf <*> px = do
    f <- pf
    fmap f px

instance Monad (Pass s) where
  return = pure
  Pass p >>= k = Pass (\s -> case p s of
    Left e -> Left e
    Right (x,s') -> runPass (k x) s')

abort :: String -> Pass s a
abort msg = Pass (\_ -> Left msg)

inspect :: (s -> a) -> Pass s a
inspect f = Pass (\s -> Right (f s,s))

modify :: (s -> s) -> Pass s ()
modify f = Pass (\s -> Right ((),f s))
