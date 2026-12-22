module OrderedMap where
import qualified Data.Map as L
import qualified Data.Map.Strict as S
import qualified Data.IntMap.Strict as I

data Key = K Int Char
instance Eq Key where
  K x _ == K y _ = x == y
instance Ord Key where
  compare (K x _) (K y _) = compare y x

main = do
  let a = S.fromListWith (++) [(K 1 'x',"first"),(K 3 'z',"third"),(K 1 'y',"next")]
      b = L.fromList [(K 2 'q',"second"),(K 1 'w',"other")]
  print [(x,c,s) | (K x c,s) <- S.toList (S.union a b)]
  print (S.elems (S.intersectionWith (,) a b))
  print (S.elems (S.difference a b))
  print (S.elems (S.map length a))
  let m = S.fromList [(x,2*x) | x <- [1..2500 :: Int]]
      rest = foldr S.delete m [1,3..2500]
  print (S.size rest, S.elemAt 111 rest, maybe (-1) id (S.lookupIndex 224 rest))
  print (L.size (L.singleton 'a' undefined))
  print (null a, length rest)
  print (I.elems (I.insertWith (\_ old -> old) 1 undefined (I.singleton 1 "old")))
  print (I.toList (I.fromList [(0,'x'),(-2,'y'),(4,'z')]))
