module Overflow where

maxInt :: Int
maxInt = 9223372036854775807
minInt = -maxInt - 1

main = do
  print (maxInt + 1)
  print (minInt - 1)
  print (maxInt * 2)
  print (negate minInt)
  -- Fixed-width wrapping is tested against a golden file, not Integer defaulting.
  print (minInt `quot` (-2))
  print (minInt `rem` (-3))
  print (minInt `div` (-3))
  print (minInt `mod` (-3))
