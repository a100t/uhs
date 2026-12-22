module Lists where

main = do
  print ([1..5] ++ [6,7])
  print (map (\x -> x * x) [1..8])
  print (filter (\x -> x `mod` 3 /= 0) [1..12])
  print (foldr (-) 0 [1,2,3])
  print [x * y | x <- [1..3], y <- [1..3], x <= y]
  print (concatMap (\x -> [x, -x]) [1..4])
  print (reverse [1..7])
  print ([9,8..1] !! 3)
  print (null [])
  print (null [1])
  print (length (concat [[1,2], [], [3,4,5]]))
  print (head (tail [10,20,30]))
