module FusionFamilies where

reduce f a [] = a
reduce f a (x:xs) = let b = f a x in seq b (reduce f b xs)

checksum :: Int -> Int
checksum n = reduce step (-5) [-3..n]
  where
    step s i = let twice = add i . add i in twice s
    add d x = (x*17-d) `mod` 43

skip :: Int -> Int
skip n = reduce (\a x -> a `mod` x) 12 [0..n]

count :: Int -> Int
count n = length (paths n)
  where
    paths 0 = [[]]
    paths k = [x:xs | xs <- paths (k-1), x <- [1..n], accept x xs 2]
    accept _ [] _ = True
    accept x (y:ys) i = x /= y && x + i /= y && accept x ys (i+2)

data Term = Value Int | Times Term Term
grow :: Int -> Int -> Term
grow 0 x = Value x
grow d x = Times (grow (d-1) (x+2)) (grow (d-1) (x-1))
productOf :: Term -> Int
productOf (Value x) = x
productOf (Times a b) = productOf a * productOf b

both :: Int -> Int -> (Int,Int,Int)
both depth x = let tree = grow depth x in
  (productOf tree, productOf (head [tree]), case tree of { Value v -> v; Times a b -> productOf a })

main = do
  print (map checksum [-8,-3,1,7,20])
  print (skip (-1))
  print (map count [0..7])
  print (map (\d -> both d 9) [0..6])
  print (productOf (Times (Value 13) (Value 7)))
