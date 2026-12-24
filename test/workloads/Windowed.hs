module Main where

-- A changing-width integer stream with skipped states and two different
-- consumers. The input controls both its size and the decisions inside it.
generate :: Int -> Int -> [Int]
generate n x
  | n <= 0 = []
  | x `mod` 7 == 3 = generate (n-1) (x+n)
  | otherwise = (x `rem` 997) : generate (n-2) (x*31+n)

walk a f [] = a
walk a f (x:xs) = let next = f a x in next `seq` walk next f xs

main = do
  c <- getChar
  let n = fromEnum c
  print (walk 11 (\a x -> a*13-x) (filter (\x -> x < 51 && x /= 2) (generate (n*1600) 4)))
  print (walk 7 (\a x -> x*a+5) (map (\x -> x+3) (generate (n*1300) 11)))
