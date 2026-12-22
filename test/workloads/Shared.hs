module Main where

-- Two consumers of a retained lazy list. Fusing either consumer must not
-- turn the other into an eager demand for the entire list.
walk :: [Int] -> Int -> Int
walk [] a = a
walk (x:xs) a = let b = (a + x*x) `mod` 100003 in b `seq` walk xs b

main = do
  c <- getChar
  let xs = map (\n -> (n-7) `mod` 289) [0..fromEnum c * 3000]
  print (walk xs 1,walk (drop 27 xs) 2,head xs,last xs)
