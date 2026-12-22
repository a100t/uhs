
module Main where

import Prelude

-- 1. CPU & Strict Accumulator Stress (tail-recursive math)
cpuStress :: Integer -> Integer -> Integer
cpuStress 0 acc = acc
cpuStress n acc =
  let next = (acc * 1664525 + 1013904223) `mod` 4294967296
   in next `seq` cpuStress (n - 1) next

-- 2. Allocation & GC Churn Stress (building and collapsing large lists)
allocStress :: Int -> Int
allocStress n =
  sum [ (x * 3 + 1) `mod` 97 | x <- [1 .. n] ]

-- 3. Thunk / Lazy Spine Stress (forces deep evaluation of a lazy tree)
data Tree = Leaf !Int | Node Tree Tree

buildTree :: Int -> Int -> Tree
buildTree 0 seed = Leaf seed
buildTree d seed =
  Node (buildTree (d - 1) (seed + 1))
       (buildTree (d - 1) (seed + 2))

sumTree :: Tree -> Int
sumTree (Leaf x)   = x
sumTree (Node l r) =
  let sl = sumTree l
      sr = sumTree r
   in sl `seq` sr `seq` (sl + sr)

main :: IO ()
main = do
  putStrLn "Running Prelude-only stress test..."

  let cpuRes = cpuStress 20000000 1
  putStrLn $ "1. CPU LCG loop result:      " ++ show cpuRes

  let allocRes = allocStress 10000000
  putStrLn $ "2. List allocation sum:      " ++ show allocRes

  -- Depth 22 creates 2^22 (~4.19 million) leaves
  let treeRes = sumTree (buildTree 22 0)
  putStrLn $ "3. Binary tree traversal:    " ++ show treeRes

  putStrLn "Done."
