{-# LANGUAGE FlexibleContexts #-}
module ForwardedClass where
import GHC.Stack (HasCallStack)
import Data.Functor.Identity

class Monad m => Counter m where
  counter :: m Int
instance Counter Identity where
  counter = Identity 42
instance Counter Maybe where
  counter = Just 7

fetch n = do
  k <- counter
  return (k+n)

via n = fetch (n+1)

class Step a where
  step :: a -> Maybe a

instance Step Int where
  step x = Just (x+1)
instance Step Bool where
  step x = Just (not x)

steps n x = if n <= (0::Int) then return x else step x >>= steps (n-1)
forward n x = steps n x

run :: HasCallStack => (Monad m,Step a) => Int -> a -> m (Maybe a)
run n x = return (forward n x)

main = do
  print (runIdentity (via 1), via 4 :: Maybe Int)
  run 3 (7::Int) >>= print
  run 3 False >>= print
  let local n a = if n == (0::Int) then Just a else step a >>= local (n-1)
  print (local 2 (3::Int),local 1 False)
