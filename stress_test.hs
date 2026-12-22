
module Main where

-- Strict left fold implemented without Data.List
strictFoldl :: (b -> a -> b) -> b -> [a] -> b
strictFoldl f z [] = z
strictFoldl f z (x : xs) =
  let z' = f z x
   in z' `seq` strictFoldl f z' xs

-- 1. Pure CPU & Tight-Loop Stress
cpuChurn :: Int -> Int
cpuChurn n = strictFoldl (\acc x -> (acc * 31 + x) `mod` 1000000007) 1 [1 .. n]

-- 2. Heap Allocation & Garbage Collection Stress (Binary Tree Churn)
data Tree = Leaf Int | Node Tree Tree

buildTree :: Int -> Int -> Tree
buildTree 0 x = Leaf x
buildTree d x = Node (buildTree (d - 1) (x + 1)) (buildTree (d - 1) (x * 2 + 1))

sumTree :: Tree -> Int
sumTree (Leaf x) = x
sumTree (Node l r) = sumTree l + sumTree r

gcChurn :: Int -> Int -> Int
gcChurn depth iterations = go iterations 0
  where
    go 0 acc = acc
    go k acc =
      let t = buildTree depth k
          s = sumTree t
          nextAcc = (acc + s) `mod` 1000000007
       in nextAcc `seq` go (k - 1) nextAcc

main :: IO ()
main = do
  let scale = 5000000
      treeDepth = 16
      treeIters = 50

  putStrLn ("Starting Haskell Stress Test (Scale: " ++ show scale ++ ")")

  let cpuRes = cpuChurn scale
  putStrLn ("CPU Loop Checksum:     " ++ show cpuRes)

  let gcRes = gcChurn treeDepth treeIters
  putStrLn ("Heap/GC Tree Checksum: " ++ show gcRes)
