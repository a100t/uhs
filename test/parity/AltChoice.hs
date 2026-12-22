module AltChoice where
import Control.Monad (guard)
import Data.Monoid (Alt(..))
import Data.Function (on)

pick :: Int -> Alt Maybe Int
pick x = do
  guard (x > 0)
  pure (x+5)

main = do
  print (getAlt (foldMap pick [-3,0,4,9]))
  print (getAlt (foldMap pick [0,-1]))
  print (getAlt (pick 7 <> error "late choice"))
  print (getAlt (mconcat [Alt [1,2],mempty,Alt [3::Int]]))
  print (((,) `on` (+1)) (3::Int) 5)
