module ExactWorkers where

accumulate :: Integer -> Integer -> Integer
accumulate 0 acc = acc
accumulate k acc =
  let x = acc * 101 - k
  in x `seq` accumulate (k-1) x

-- A large intermediate does not imply a large result.
advance :: Integer -> Integer -> Integer
advance k acc | k <= 0 = acc
              | otherwise = advance (k-1) ((acc*637 + k) `mod` 65537)

main = do
  print [accumulate n a | a <- [-5,0,2^60,2^90], n <- [0,1,3,19]]
  print [advance 100 a | a <- [-1,0,2^62,2^85]]
  let lo = -9223372036854775808 :: Integer
  print (negate lo,abs lo,lo-1,lo `div` (-1),lo `mod` (-1))
  print (0 `seq` 2 + 3 :: Int)
