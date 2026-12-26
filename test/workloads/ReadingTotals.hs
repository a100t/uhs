module Main where

import Data.List (foldl')

-- Replay a shared stream of signed sensor readings. Accumulate the
-- calibrated total and the drift between successive accepted samples.
readings :: Int -> Int -> [Int]
readings 0 _ = []
readings n x = let y = (x*73 + n) `mod` 4093 in (y-2046) : readings (n-1) y

total :: Int -> [Int] -> Int
total bias xs = foldl' (+) 0 (map (\x -> (x*11 - bias) `quot` 7) xs)

drift :: Int -> [Int] -> Int
drift limit xs = foldl' (\a x -> (a*15 + x) `quot` 16) 0 (filter (\x -> x < limit) xs)

main = do
  c <- getChar
  let n = fromEnum c
      xs = readings (n*900) n
  print (total n xs,drift (n*3) xs)
