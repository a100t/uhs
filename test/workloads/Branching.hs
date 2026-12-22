module Main where

data Expr = Atom Int | Add Expr Expr | Sub Expr Expr

build :: Int -> Int -> Expr
build 0 seed = Atom (seed `mod` 251)
build depth seed =
  let left = build (depth-1) (seed*3+1)
      right = build (depth-1) (seed-3)
  in if seed < 0 then Sub left right else Add left right

eval :: Expr -> Int
eval (Atom x) = x
eval (Add l r) = eval l + eval r
eval (Sub l r) = eval l - eval r

main = do
  c <- getChar
  print (eval (build 18 (fromEnum c - 65)))
