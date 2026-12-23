module Main where

-- Search a sequence with changing thresholds. Inputs are supplied at run
-- time, and the first failing test ends each search.
weight :: Int -> Int
weight i = if i <= 0 then 1 else 3 * weight (i-1)

inside :: Int -> Int -> Int -> Bool
inside seed n i
  | i > n = True
  | otherwise =
      let w = weight i
          left = seed `mod` w
          right = (n-i)*53
          diff = if left < right then right-left else left-right
      in if left < i || (diff > 17 && diff `mod` 13 /= 0)
           then inside seed n (i+1)
           else False

count :: Int -> Int -> Int
count n a
  | n <= 0 = a
  | inside (n*73-119) 10 1 = let b = a+n in b `seq` count (n-1) b
  | otherwise = count (n-1) a

main = do
  c <- getChar
  print (count (fromEnum c * 430) 0)
