module Bounds where

hi = 9223372036854775807
lo = -9223372036854775808

main = do
  print (length [hi..hi])
  print (length [hi-3,hi-1..hi])
  print (length [lo+3,lo+1..lo])
  print (length [lo,hi..hi])
  print (length [hi,lo..lo])
  print (length [hi..])
  print ([5,5..10] !! 1000)
  print (lo `quot` (-1))
  print (lo `rem` (-1))
  print (lo `div` (-1))
  print (lo `mod` (-1))
