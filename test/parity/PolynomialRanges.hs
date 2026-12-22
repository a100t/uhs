module PolynomialRanges where

poly :: Int -> Int
poly x = (3*x - 11)*(2*x + 7) + 5

overflow :: Int -> Int
overflow x = (9223372036854775807 * x + 2) * (x - 19)

cubic :: Int -> Int
cubic x = x*x*x

run :: Int -> Int -> (Int,Int,Int)
run a b = (foldr (+) 7 (map poly [a..b]),
           foldr (+) (-3) (map overflow [a..b]),
           foldr (+) 1 (map cubic [a..b]))

main = do
  print [run a b | a <- [-8..7], b <- [-6..9]]
  print (run minBound (minBound+19),run (maxBound-20) maxBound,run maxBound minBound)
