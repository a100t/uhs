module Main where

-- Build a stream of variable-width reports before checking their fields.
data Report = Idle | Sample Int | Span Int Int | Reset Int

batch :: Int -> [Report] -> [Report]
batch 0 xs = xs
batch n xs | n `rem` 5 == 0 = batch (n-1) (Reset n : xs)
           | n `rem` 3 == 0 = batch (n-1) (Span n n : xs)
           | n `rem` 2 == 0 = batch (n-1) (Idle : xs)
           | otherwise = batch (n-1) (Sample n : xs)

digest :: Int -> [Report] -> Int
digest a [] = a
digest a (r:rs) = let v = case r of
                            Idle -> a-1
                            Reset n -> n-a
                            Sample n -> a+n*5
                            Span x y -> a+x-y*3
                   in v `seq` digest v rs

main = do
  c <- getChar
  print (digest 1 (batch (fromEnum c*600) []))
