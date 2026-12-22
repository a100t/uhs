module Traverse where
import Control.Applicative (liftA2)
import Control.Monad (forM)
import Control.Monad.Identity

walk :: [Int] -> Identity [Int]
walk xs = forM xs (\n -> do { y <- Identity (n+1); pure (2*y) })

main = do
  print (runIdentity (walk [1..6]))
  print (runIdentity (liftA2 (+) (Identity (9::Int)) (pure 4)))
  print (maybe [] id (mapM (\i -> if i < 0 then Nothing else Just i) ((-1::Int) : undefined)))
  print (maybe (0::Int) id (liftA2 (+) (Just 3) (Just 4)))
  print (liftA2 (+) [1,2] [3,4::Int])
  ys <- forM [1..4] (\n -> do { print n; return (n+1 :: Int) })
  print ys
  print (runIdentity ((\n -> return (n+1 :: Int)) =<< Identity 6))
