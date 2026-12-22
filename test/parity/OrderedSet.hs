module OrderedSet where

import qualified Data.Set as S

data Key = Key Int Char

instance Eq Key where
  Key a _ == Key b _ = a == b

instance Ord Key where
  compare (Key a _) (Key b _) = compare b a

flatten xs = [(k,c) | Key k c <- S.toList xs]

combine :: Ord a => [S.Set a] -> S.Set a
combine sets = S.unions sets

main = do
  let a = S.fromList [Key 3 'a',Key 1 'b',Key 3 'c']
      b = S.fromList [Key 4 'd',Key 3 'e',Key 2 'f']
  print (flatten a)
  print (flatten (combine [a,b]))
  print (flatten (S.intersection a b))
  print (flatten (b `S.difference` a))
  print (S.member (Key 1 'z') a)
  print (S.toList (S.map (\(Key k _) -> k) b))
  let s = S.fromList [1..4096::Int]
      t = foldr S.delete s [1,3..4095]
      u = S.filter (\i -> i > 2048 && i < 2072) t
  print (S.size s,S.size t,S.findMin t,S.findMax t)
  print (S.toAscList u)
  print (S.foldl' (+) 0 t)
