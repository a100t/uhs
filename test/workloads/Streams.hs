module Main where

prices :: Int -> Int
prices n = sum [((i*i-9) `mod` 127) - i | i <- [-13..n], i `mod` 5 /= 2]

volume :: Int -> Int
volume n = length (filter (>37) (map (\x -> (x*9-17) `mod` 101) [4..n]))

main = do
  c <- getChar
  let n = fromEnum c * 8000
  print (prices n, volume n)
