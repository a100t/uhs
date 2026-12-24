module Main where

-- Keep both the original and selected stream live across two passes.
-- Small chunks and a shared tail exercise append, map and filter updates.
blocks :: Int -> [Int]
blocks 0 = []
blocks n = [n,n+1,n+2] ++ blocks (n-1)

digest :: [Int] -> Int -> Int
digest [] acc = acc
digest (x:xs) acc = let v = acc*17+x in v `seq` digest xs v

main = do
  c <- getChar
  let n = fromEnum c
      raw = map (\i -> i*7+n) (blocks (n*120))
      selected = filter (\x -> x `rem` 11 < 5) raw
  print (digest selected 3,digest raw 7,digest selected 11)
