
module Main where

import Prelude

-- 1. Pure Register/ALU Tail-Call Loop (Collatz / 3n+1 steps)
-- Zero heap structures; only strict Int register updates
collatzSteps :: Int -> Int -> Int
collatzSteps 1 steps = steps
collatzSteps n steps
  | n `mod` 2 == 0 = collatzSteps (n `div` 2) (steps + 1)
  | otherwise      = collatzSteps (3 * n + 1) (steps + 1)

collatzStress :: Int -> Int -> Int
collatzStress 0 maxSteps = maxSteps
collatzStress n maxSteps =
  let s = collatzSteps n 0
      nextMax = if s > maxSteps then s else maxSteps
   in nextMax `seq` collatzStress (n - 1) nextMax

-- 2. Branching Recursion Stress (Tak / Takeuchi function)
-- Heavy function-call dispatch and branching with tiny stack depth and zero heap
tak :: Int -> Int -> Int -> Int
tak x y z
  | y < x     = tak (tak (x - 1) y z)
                    (tak (y - 1) z x)
                    (tak (z - 1) x y)
  | otherwise = z

takStress :: Int -> Int -> Int
takStress 0 acc = acc
takStress n acc =
  let res = tak 24 16 8
      next = acc + res
   in next `seq` takStress (n - 1) next

-- 3. Tight Bitwise-Style / Modular Arithmetic Loop
-- Tests raw instruction throughput and tail-call optimization
mathLoop :: Int -> Int -> Int
mathLoop 0 acc = acc
mathLoop n acc =
  let x = ((acc * 1103515245) + 12345) `mod` 2147483647
   in x `seq` mathLoop (n - 1) x

main :: IO ()
main = do
  putStrLn "Running low-heap CPU & call-dispatch stress test..."

  let cRes = collatzStress 250000 0
  putStrLn $ "1. Max Collatz steps (1..250k): " ++ show cRes

  let tRes = takStress 40 0
  putStrLn $ "2. Takeuchi (tak 24 16 8 x40):  " ++ show tRes

  let mRes = mathLoop 50000000 42
  putStrLn $ "3. Tight LCG loop (50M iters):  " ++ show mRes

  putStrLn "Done."
