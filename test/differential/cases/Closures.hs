module Closures where

adder n = \x -> x + n
applyTwice f x = f (f x)
local n = let base = n * 3
              step x = x + base
          in step (step n)

main = do
  print (map (adder 5) [1..6])
  print (applyTwice (adder 7) 10)
  print (local 4)
  let a = 3
      b = 7
      f x = (x + a) * b
  print (map f [0..5])
  print (applyTwice (\x -> x * x + 1) 2)
