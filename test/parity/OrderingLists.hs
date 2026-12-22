module OrderingLists where
import Data.List (maximumBy,minimumBy)
data Level = Low | Medium Int | High deriving (Eq,Ord)
main = do
  print (compare "path" "path/sub")
  print (compare (1:undefined) [2 :: Int])
  print (compare (replicate 20000 'x' ++ "z") (replicate 20000 'x' ++ "a"))
  print (compare (Medium 5) High)
  print (compare (Medium 2) (Medium 4))
  print (compare (Low,undefined :: Int) (Medium 0,0))
  print (maximumBy (\a b -> EQ) [1,2,3 :: Int],minimumBy (\a b -> EQ) [1,2,3 :: Int])
  print (maximum ["a","a0","0"])
