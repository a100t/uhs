module Optimizer where

shift x = ((x + 7) + 8) + 0
mul x = ((x * 2) * 5) * 1
sumRange a b = foldr (+) 13 [a..b]
always x y = const x y
shadow length map = length (map 3 4)
local x = let (a,b) = (x,undefined) in a

main = do
  print (shift 42)
  print (mul 19)
  print (shift (-13) + shift 6)
  print (always 7 (1 `div` 0))
  print (local 42)
  print (shadow (+1) (*))
  print (sumRange (-30) 10)
  print (sumRange 12 4)
  print (sumRange 0 85)
  print (length (map (\x -> error "forced") ['a'..'m']))
  print (False && error "forced")
  print (True || error "forced")
  print (1 + 2 * 3 == 7)
  print (23 * 4 `div` 5)
  print (-7 + 2 * 5)
  print (foldr (+) 5 (map (\x -> x*x) [1..100]))
  print (foldr (+) 6 (map fromEnum ['a'..'z']))
  print (foldr (+) 7 (map (error "empty") [5..1]))
  print (case error "wildcard" of _ -> 17)
  print (case error "unused binder" of x -> 19)
  print (if 2 + 2 == 4 then 3 else error "wrong branch")
  print (7 == 1 + 2 * 3)
  print ([1,2] == 1 : [2])
