{-# LANGUAGE BangPatterns #-}
module KernelEquations where

-- A strict fall-through equation must not become the whole function.
offset :: Int -> Int
offset 0 = 77
offset !n = n + 1

weighted :: Int -> Int -> Int
weighted 0 _ = 31
weighted !n !x = n * x + 1

ratio :: Double -> Double -> Double
ratio !x !y | y == 0.0 = 0.0
ratio !x !y = x / y

main = do
  print (map offset [0,1,2,0,-1])
  print (weighted 0 5,weighted 3 9)
  print (ratio 6.0 0.0,ratio 6.0 2.0)
