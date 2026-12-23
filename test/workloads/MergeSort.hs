module Main where

sort :: [Int] -> [Int]
sort [] = []
sort [x] = [x]
sort xs = case splitAt (length xs `div` 2) xs of
  (a,b) -> merge (sort a) (sort b)
  where
    merge [] ys = ys
    merge ys [] = ys
    merge a@(x:xs) b@(y:ys) = if x <= y then x : merge xs b else y : merge a ys

digest :: Int -> [Int] -> Int
digest a [] = a
digest a (x:xs) = let v = 31*a+x in v `seq` digest v xs

main = do
  c <- getChar
  let n = fromEnum c
      keys = [(i*i+7*i+n) `mod` 997 | i <- [1..n*150]]
  print (digest 0 (sort keys))
