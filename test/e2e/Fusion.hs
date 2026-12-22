module Fusion where

count n = length (map (\x -> error "forced") [1..n])
total start end = foldr (+) 0 [start..end]

square :: Int -> Int
square x = x*x

squares :: Int -> Int -> Int
squares a b = foldr (+) 0 (map square [a..b])

-- There are 2^64-1 transitions. The signed distance would overflow.
steps :: Int -> Int -> Int
steps n acc = if n <= (-9223372036854775808) then acc else steps (n-1) (acc+1)

main = do
  print (count 1000000000)
  print (total 1 1000000000)
  print (total 9223372036854775806 9223372036854775807)
  print (total (-9223372036854775808) 9223372036854775807)
  print (total 5 (-6))
  print (length [(-9223372036854775808)..9223372036854775807])
  print (length [(-9223372036854775808)..9223372036854775806])
  print (total (-9223372036854775808) 9223372036854775806)
  print (squares minBound maxBound)
  print (squares minBound (maxBound-1))
  print (squares 0 maxBound)
  print (steps maxBound 0)
