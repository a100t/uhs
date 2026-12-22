module RatioProbabilities where
import Data.Ratio
import Data.List (sortOn)
import Data.Ord (Down(..))

combine :: [[(Ratio Int,String)]] -> [(Ratio Int,String)]
combine branches = sortOn (Down . fst) (foldl1 merge (map (scale (length branches)) branches))
  where
    scale n xs = map (\(p,x) -> (p / (n % 1),x)) xs
    merge ((a,x):xs) ((b,y):ys) = (a+b,x++y) : merge xs ys
    merge xs [] = xs
    merge [] ys = ys

main = do
  let p = 2 % 5 :: Ratio Int
      q = 4 % (-6) :: Ratio Int
  print (numerator q,denominator q,abs q,negate p)
  print [p+q,p-q,p*q,p/q,2-p,fromIntegral (7::Int) + p]
  print (p > 3%10,1%4 < p,compare q p,max p (1%2),p == 4%10)
  print (combine [[(p,"a"),(1,"b"),(p,"c")],[(p,"A"),(1,"B"),(p,"C")]])
  let r = ((2^100+1) % 3) :: Rational
  print (r+1,r-1,r/r,r > 10,fromRational (1%3) :: Ratio Int)
  print (showsPrec 8 q "!")
