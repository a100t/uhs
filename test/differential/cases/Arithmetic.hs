module Arithmetic where

main = do
  print (2 + 3 * 4)
  print ((2 + 3) * 4)
  print (20 - 6 - 3)
  print (20 - (6 - 3))
  print (2 ^ 3 ^ 2)
  print (2 * 3 ^ 2 + 1)
  print (100 `div` 7 + 2 * 5)
  print (negate 5 + 10)
  print (-7 + 2 * 5)
  print (min 9 (max 3 7))
  print ((1 + 2) * (3 + 4) - 5 * 6)
