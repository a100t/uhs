module StreamEdges where

-- Exercise mixed uses of one producer, including an unfused escape. Force
-- shared endpoints and test the drop check across both signed boundaries.
foldDigits :: [Int] -> Int -> Int
foldDigits [] a = a
foldDigits (x:xs) a = let b = (a*17-x) `mod` 29 in b `seq` foldDigits xs b

observe :: Int -> Int -> (Int,Int,Int,Int,[Int])
observe lo hi =
  let xs = map (\x -> (x*37-3) `mod` 11) [lo..hi]
  in (foldDigits xs 0,foldDigits (drop 4 xs) 9,head xs,last xs,take 3 xs)

power :: Int -> Int
power n = product [x+2 | x <- [-1..n], x `mod` 3 /= 0]

periodic :: Int -> Int -> Int
periodic a b = sum [x `mod` 11 - 4 | x <- [a..b]]

main = do
  print (observe minBound (minBound+1),observe (maxBound-6) maxBound,observe (-11) 3)
  print (map power [-2,0,9,17,24])
  print [periodic a b | (a,b) <- [(1,0),(-8,5),(-27,22),(maxBound-67,maxBound)]]
  print (length (filter (/= '-') (concatMap show [minBound, -1, 0, maxBound :: Int])))
  print (length (concatMap (\x -> [undefined,x]) [1..9::Int]))
  print (last (take 2 (undefined:3:undefined)) :: Int)
  print (length (reverse (map (error "unneeded") [1..50::Int])))
  let last xs = 87 :: Int
  print (last (take 1 [10::Int]))
