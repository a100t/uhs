module BigInt where

big = 4611686018427387904
maxi = 9223372036854775807

pick x = case x of
  9223372036854775807 -> "max"
  0 -> "zero"
  _ -> "other"

main = do
  print big
  print (big * 2)
  print maxi
  print (maxi + 1)
  print (negate maxi)
  print (big == 4611686018427387904)
  print (big < maxi)
  print (maxi == 9223372036854775807)
  print (pick maxi)
  print (pick (maxi - 1))
  print (foldr (+) 0 [big, big, big])
  print (-9223372036854775808 :: Int)
  print ((-9223372036854775808 :: Int) `div` (-1))
