module Main where

-- Fold over a shared, irregular sequence, once with a predicate and once
-- with a transformation. The accumulator is sensitive to input order.
scan [] a _ = a
scan (x:xs) a f = let next = f a x in next `seq` scan xs next f

collect 0 _ = []
collect n x = let y = (x*31+n) `mod` 997 in y : collect (n-1) y

main = do
  c <- getChar
  let n = fromEnum c
      xs = collect (n*410) 3
      run = scan (filter (\x -> x > n && x `rem` 7 /= 0) xs) n (\a x -> a*7-x)
      echo = scan (map (\x -> n-x) xs) 1 (\a x -> 3*a+x)
  print (run,echo)
