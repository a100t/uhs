module WorkerBounds where

divide :: Int -> Int
divide x = x `div` 7 + x `mod` 5 + x `quot` 4 + x `rem` 11

-- The first step fits, the second overflows. The fallback must see the
-- original parameters even after a series of register updates.
large :: Integer -> Integer -> Integer
large 0 a = a
large n a = let next = a*10000000+1 in next `seq` large (n-1) next

main = do
  print (map divide [minBound,-18,-7,-1,0,1,7,19,maxBound])
  print (large 4 (-400000),large 2 (2^74))
  let big = 2^1720 + 711 :: Integer
      den = 2^1100 - 97 :: Integer
  print (big == den * (big `div` den) + big `mod` den)
  print ((big - big) * den, (-big) `mod` 31)
