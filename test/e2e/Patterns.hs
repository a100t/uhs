{-# LANGUAGE BangPatterns, LambdaCase, MultiWayIf, BlockArguments #-}
module Patterns where

data Choice a = None | Some a

value = \case
  None -> 0
  Some n -> n

score n = if | n < 0 -> 1
             | n == 0 -> 2
             | otherwise -> 3

lazy ~(Some x) y = if y then x else 8
strict !x = x + 1
use f x = f x
partial p = let (Some n, [a,b]) = p in n + a + b

main = do
  print (value (Some 17))
  print (lazy (error "not forced") False)
  print (lazy (Some 9) True)
  print (score (-5) + score 2 + score 0)
  print (strict 41)
  print (partial (Some 3, [4,5]))
  print (let Some x = error "unused pattern" in 31)
  print (let !n = 7 + 8 in n*n)
  print (use (\case { None -> 1; Some a -> a }) None)
  print if True then 42 else 0
