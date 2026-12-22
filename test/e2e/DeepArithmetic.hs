module DeepArithmetic where

left acc xs = case xs of
  [] -> acc
  x:rest -> left (acc + x) rest

right n acc = if n == 0 then acc else right (n-1) (n - acc)
twice x = x + x
unused n acc = if n == 0 then 7 else unused (n-1) (acc * undefined)

main = do
  print (left 0 [1..10000])
  print (twice (left 0 [1..100000]))
  print (right 100000 3)
  print (left 9223372036854775807 [1..100000])
  print (unused 10000 1)
  print (foldr (+) 0 (map (\x -> x+1) [1..100000]))
  print (foldr (+) 0 (map (\x -> x) [9223372036854775806..9223372036854775807]))
