module Floating where

main = do
  print (0.1 + 0.2 :: Double)
  print (1.0000000000000002 :: Double)
  print (0.01 :: Double)
  print (1.0e7 :: Double)
  print ((-0.0) :: Double)
  print (0.0 / 0.0 == (0.0 / 0.0 :: Double))
