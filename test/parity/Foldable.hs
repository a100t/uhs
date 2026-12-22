module Foldable where
import Data.List (foldl')
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import Control.Monad ((<$!>))

collapse :: Foldable t => t Int -> Int
collapse = foldl' (\x y -> 10*x + y) 0

right xs = foldr (:) [] xs

collect :: (Monad m,Foldable t) => (a -> m b) -> t a -> m [b]
collect f = foldr (\x rest -> do { y <- f x; (y:) <$!> rest }) (return [])

main = do
  print (collapse [1,2,3])
  print (collapse (Just 7))
  print (collapse Nothing)
  print (collapse (S.fromList [3,1,1,2]))
  print (collapse (M.fromList [('z',3),('b',2),('a',1)]))
  let s = S.fromList [4,2,1::Int]
  print (maybe [] id (collect (Just . (+1)) s))
  print (any (>3) s,all (<6) s)
  print (sum s, product s, right s, right (Just 'k'))
  print (sum [1.25,0.5::Double])
  mapM_ print s
