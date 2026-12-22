module Affine where

down :: Int -> Int -> Int
down n a = if n <= (-5) then a else
  let t = a * (-7) - n * 31 + 9 in t `seq` down (n-1) t

up :: Int -> Int -> Int
up a i | i >= 150 = a
       | otherwise = up (13 * a + i - 4) (i+1)

-- Neither an accumulator-dependent product nor a non-unit step is affine
-- in the supported sense. Both must still use the ordinary recursive path.
nonlinear :: Int -> Int -> Int
nonlinear n a = if n <= 0 then a else nonlinear (n-1) (a*a+n)
stride :: Int -> Int -> Int
stride n a = if n <= 0 then a else stride (n-3) (a+2*n)

main = do
  print [down n a | n <- [-7,-5,-4,0,1,8,16,17,99,512], a <- [minBound,-8,0,27,maxBound]]
  print [up 42 n | n <- [-2,0,16,147,148,149,150,151]]
  print (nonlinear 13 3, stride 23 1)
