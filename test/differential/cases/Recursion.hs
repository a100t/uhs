module Recursion where

fact n = if n == 0 then 1 else n * fact (n - 1)

fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

evenN n = if n == 0 then True else oddN (n - 1)
oddN n = if n == 0 then False else evenN (n - 1)

sumAcc acc xs = case xs of
  [] -> acc
  x : rest -> sumAcc (acc + x) rest

gcdU a b = if b == 0 then a else gcdU b (a `mod` b)

main = do
  print (fact 12)
  print (fib 15)
  print (evenN 101)
  print (oddN 101)
  -- Keep the reference interpreter within its native stack limit. Deep
  -- lazy chains are exercised independently by e2e/DeepArithmetic.hs.
  print (sumAcc 0 [1..1000])
  print (gcdU 1071 462)
