
module Main where

strictFoldl :: (b -> a -> b) -> b -> [a] -> b
strictFoldl f z [] = z
strictFoldl f z (x : xs) =
  let z' = f z x
   in z' `seq` strictFoldl f z' xs

-- 1. Zero-Allocation Tail-Call Loop (Tests TCO & raw arithmetic)
tailMath :: Int -> Int
tailMath limit = go 1 1
  where
    go i acc
      | i > limit = acc
      | otherwise =
          let next = ((acc * 1664525 + 1013904223) `xorShift` i) `mod` 1000000007
           in next `seq` go (i + 1) next

    xorShift a b = (a * 31 + b * 17) `mod` 1000000007

-- 2. Higher-Order Closure Allocation & Indirect Calls
closureChurn :: Int -> Int
closureChurn n = strictFoldl applyStep 1 [1 .. n]
  where
    makeStep k =
      let f x = (x * 7 + k) `mod` 1000000007
          g y = (y * 13 + k * 3) `mod` 1000000007
       in f . g

    applyStep acc k =
      let fn = makeStep k
          res = fn acc
       in res `seq` res

-- 3. Backtracking Search & Pattern Matching (12-Queens)
nQueens :: Int -> Int
nQueens boardSize = length (solve boardSize)
  where
    solve 0 = [[]]
    solve k =
      [ q : qs
      | qs <- solve (k - 1),
        q <- [1 .. boardSize],
        isSafe q qs 1
      ]

    isSafe _ [] _ = True
    isSafe q (q' : qs) dist =
      q /= q'
        && abs (q - q') /= dist
        && isSafe q qs (dist + 1)

-- 4. Live Heap Retention + GC Stress (Trees kept alive across allocations)
data Tree = Leaf Int | Node Tree Tree

buildTree :: Int -> Int -> Tree
buildTree 0 x = Leaf x
buildTree d x = Node (buildTree (d - 1) (x + 1)) (buildTree (d - 1) (x * 2 + 1))

sumTree :: Tree -> Int
sumTree (Leaf x) = x
sumTree (Node l r) = sumTree l + sumTree r

liveHeapChurn :: Int -> Int -> Int -> Int
liveHeapChurn depth keepCount cycles = go cycles [] 0
  where
    go 0 survivors acc =
      strictFoldl (\s t -> (s + sumTree t) `mod` 1000000007) acc survivors
    go k survivors acc =
      let fresh = buildTree depth k
          freshSum = sumTree fresh
          -- Keep up to `keepCount` trees alive in memory to force GC traversal
          survivors' = take keepCount (fresh : survivors)
          nextAcc = (acc + freshSum) `mod` 1000000007
       in nextAcc `seq` go (k - 1) survivors' nextAcc

-- 5. Deep Thunk Chain (Tests lazy graph reduction & evaluation stack)
thunkChain :: Int -> Int
thunkChain n = buildThunk n 0
  where
    buildThunk 0 acc = acc
    buildThunk k acc = buildThunk (k - 1) (acc + 1)

main :: IO ()
main = do
  putStrLn "=== BIG HASKELL STRESS SUITE ==="

  let r1 = tailMath 50000000
  putStrLn ("1. Tail-Call Math (50M):       " ++ show r1)

  let r2 = closureChurn 3000000
  putStrLn ("2. Closure Churn (3M):         " ++ show r2)

  let r3 = nQueens 12
  putStrLn ("3. 12-Queens Solutions:        " ++ show r3)

  -- Depth 17 = 262,143 nodes per tree; keeps 16 trees (~4.2M live nodes) in RAM
  let r4 = liveHeapChurn 17 16 40
  putStrLn ("4. Live-Heap GC Trees (40x17): " ++ show r4)

  let r5 = thunkChain 500000
  putStrLn ("5. Deep Thunk Chain (500k):    " ++ show r5)

  putStrLn "=== COMPLETE ==="
