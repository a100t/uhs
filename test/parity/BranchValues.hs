module BranchValues where

check a b | a == b = 'e'
          | a < b = 'l'
          | a >= b = 'g'
          | otherwise = 'u'

lazy x y = if x then if y then 1 else 2 else 3

main = do
  let xs = [minBound,-9223372036854775807,-3,0,1,2305843009213693952,maxBound] :: [Int]
  print [check x y | x <- xs, y <- xs]
  print (check 'z' 'A',check "ab" "aba",check [True,False] [True,True])
  let nan = 0.0 / 0.0 :: Double
  print (check nan nan,check 0.0 (-0.0::Double))
  print (lazy False undefined,lazy True (length [1..2000::Int] == 2000))
  let otherwise = False
  print (if otherwise then 'x' else 'y')
