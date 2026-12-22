module Laziness where

main = do
  print (head (map (\x -> x * 2) [1..]))
  print ([10,20..] !! 4)
  print (const 42 undefined)
  print (False && undefined)
  print (True || undefined)
  let shared = 21 * 2
  print (shared + shared)
  print (seq 7 11)
  print (head (filter (\x -> x `mod` 7 == 0) [1..]))
  print (length (map (\x -> x + 1) [1..100]))
  print (fst (19, undefined))
