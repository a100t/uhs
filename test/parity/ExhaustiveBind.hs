module ExhaustiveBind where
import Data.Functor.Identity

data Cell a = Cell { value :: a, count :: Int }
wrapper :: Identity Int
wrapper = do
  Cell (x,y) n <- pure (Cell (2,3) 5)
  Identity z <- pure (Identity n)
  return (x*y+z)

filtered :: [Int]
filtered = do
  Cell (Just x) n <- [Cell Nothing 2,Cell (Just 4) 5]
  return (x+n)

main = print (runIdentity wrapper,filtered)
