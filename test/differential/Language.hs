module Language where

data Tree = Leaf Int | Node Tree Tree

sumTree t = case t of
  Leaf n -> n
  Node l r -> sumTree l + sumTree r

depth t = case t of
  Leaf _ -> 1
  Node l r -> 1 + max (depth l) (depth r)

fact :: Int -> Int
fact n = if n == 0 then 1 else n * fact (n - 1)

take n xs =
  if n <= 0 then []
  else case xs of
    [] -> []
    y : ys -> y : take (n - 1) ys

classify n
  | n < 0 = "negative"
  | n == 0 = "zero"
  | otherwise = "positive"

tree = Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Leaf 4))

main = do
  print (sumTree tree)
  print (depth tree)
  print (fact 10)
  print (length (take 1000 [1..]))
  print (foldr (+) (0 :: Int) (take 1000 (map (\x -> x + 1) [1..])))
  print (length (filter (\x -> x `mod` 3 == 0) [1..1000]))
  print (classify (-3))
  print (classify 0)
  print (classify 9)
  print (let x = 7; y = x * 6 in y)
  print ((\x y -> x - y) 10 3)
  print (id 42)
  print (const 8 undefined)
  print (null [])
  print (null [1])
  print (reverse [1, 2, 3] !! 0)
  print (length (concat [[1, 2], [3]]))
  print (and [True, True, False])
  print (or [False, False, True])
  print (fst (1, 2))
  print (snd (1, 2))
  print (min 3 5)
  print (max 3 5)
