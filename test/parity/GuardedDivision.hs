module GuardedDivision where

adjust :: Int -> Int -> Int
adjust _ 0 = 91
adjust n d = n `mod` d + 3 * (n `rem` d)

project :: Int -> Int -> Int
project x y | y > 0 = x `quot` y
            | y < 0 = x `div` y
            | otherwise = 17

pieces :: Int -> Int -> Int
pieces x y = if y == 0 then 39 else
  let t = x `mod` y
      a = if t < 4 then t - y else x + t
      b = a `rem` y
  in a `seq` b `seq` b+a

-- A fact used in one iteration must not be assumed on the back edge.
walk :: Int -> Int -> Int
walk x d = if d <= 0 then x else walk (x `div` d + d) (d-1)

nest :: Int -> Int -> Int
nest 0 x = x
nest n x = let part = walk (x-n) n
               total = x+part
           in total `seq` nest (n-1) total

lazy :: Int -> Int -> Int
lazy x d = let q = x `div` d in if d == 0 then 4 else q

main = do
  let xs = [minBound,-115,-1,0,1,66,maxBound] :: [Int]
      ds = [minBound,-7,-2,0,2,3,maxBound] :: [Int]
  print [adjust x d | x <- xs,d <- ds]
  print [project x d | x <- xs,d <- ds]
  print [pieces x d | x <- xs,d <- ds]
  print (walk 40 10000,lazy undefined 0,adjust undefined 0,project undefined 0)
  print (map (nest 75) xs)
