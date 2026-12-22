module Numeric where

a :: Int
a = -7
b :: Int
b = 3

main = do
  print (a `div` b)
  print (a `mod` b)
  print (a `quot` b)
  print (a `rem` b)
  print (7 `div` (-3))
  print (7 `mod` (-3))
  print (7 `quot` (-3))
  print (7 `rem` (-3))
  print ((-7) `div` (-3))
  print ((-7) `mod` (-3))
  print (2 ^ 10 :: Int)
  print (1.0 / 3.0)
  print (0.0 / 0.0)
  print (1.0 / 0.0)
  print ((-1.0) / 0.0)
  print (1.0e20)
  print (1.5e-10)
  print (min (0.0 / 0.0) 1.0)
  print (max (0.0 / 0.0) 1.0)
  print (min 1.0 (0.0 / 0.0))
  print (max 1.0 (0.0 / 0.0))
  print (2.0 ** 10.0)
  print ((\x -> (-x)) (5 :: Int))
  print ((\x -> (-x)) 2.5)
  print 'x'
  print "line\nquote\"tab\tend"
