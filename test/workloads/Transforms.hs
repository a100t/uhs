module Main where

-- A runtime-selected transformation and a binary combiner are carried
-- across the loop. Neither has a single statically known implementation.
transform :: Bool -> Int -> Int
transform flag = if flag then (\x -> x*11-7) else (\x -> x+9)

combine :: Int -> Int -> Int -> Int
combine n = if n < 90 then (\a b -> b-a*3) else (\a b -> a+b*5)

run :: (Int -> Int) -> Int -> Int -> (Int -> Int -> Int) -> Int
run f x i g = if i <= 0 then x else
  let v = g i (f x)
  in v `seq` run f v (i-1) g

main = do
  c <- getChar
  let n = fromEnum c
  print (run (transform (n > 60)) 7 (n*3200) (combine n))
