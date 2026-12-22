
module Main where

import Prelude

-- 1. Lazy String ([Char]) & Higher-Order Pipeline Stress
-- Replaced `succ c` with explicit digit mapping for minimal Preludes
stringStress :: Int -> Int
stringStress n =
  let base = concatMap show [1 .. n]
      transformed = map shiftChar (filter (/= '0') base)
   in length (reverse transformed)
  where
    shiftChar '1' = '2'
    shiftChar '2' = '3'
    shiftChar '3' = '4'
    shiftChar '4' = '5'
    shiftChar '5' = '6'
    shiftChar '6' = '7'
    shiftChar '7' = '8'
    shiftChar '8' = '9'
    shiftChar _   = '1'

-- 2. Non-Tail-Recursive Stack Stress (McCarthy 91)
mc91 :: Int -> Int
mc91 n
  | n > 100   = n - 10
  | otherwise = mc91 (mc91 (n + 11))

stackStress :: Int -> Int
stackStress iterations =
  sum [ mc91 (x `mod` 105) | x <- [1 .. iterations] ]

-- 3. Quadratic List Re-traversal / Retention Stress
retentionStress :: Int -> Int
retentionStress n =
  go [1 .. n] 0
  where
    go [] acc = acc
    go xs@(_ : rest) acc =
      let step = acc + last (take 500 xs)
       in step `seq` go rest step

main :: IO ()
main = do
  putStrLn "Running Prelude-only stress test..."

  let strRes = stringStress 600000
  putStrLn $ "1. Lazy String pipeline length: " ++ show strRes

  let stkRes = stackStress 2000000
  putStrLn $ "2. Deep recursion (McCarthy 91): " ++ show stkRes

  let retRes = retentionStress 40000
  putStrLn $ "3. Sliding retention sum:       " ++ show retRes

  putStrLn "Done."
