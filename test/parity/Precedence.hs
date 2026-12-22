module Precedence where

main = do
  print (-2 ^ 2 :: Int)
  print ((-2) ^ 2 :: Int)
  print (-7 `div` 3 :: Int)
  print ((-7) `div` 3 :: Int)
  print (-5 `mod` 3 + 17 :: Int)
  print (-2 ^ 3 ^ 2 + 4 * 5 :: Int)
