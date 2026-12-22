module ForwardedOrd where
import qualified Data.Set as S
data D = D Int deriving Eq
instance Ord D where
  compare (D a) (D b) = compare b a

ordered xs = S.toList (S.fromList xs)

orderedPairs [] = []
orderedPairs [x] = [x]
orderedPairs (x:y:xs) = ordered [x,y] ++ orderedPairs xs

firstTwo :: Ord a => [a] -> [a]
firstTwo xs = take 2 (ordered xs)

main = do
  print (firstTwo [9,4,1 :: Int])
  print [n | D n <- firstTwo [D 4,D 1,D 9]]
  print [n | D n <- orderedPairs [D 2,D 9,D 7]]
