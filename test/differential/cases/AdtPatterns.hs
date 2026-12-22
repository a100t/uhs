module AdtPatterns where

data Shape = Point | Circle Int | Rect Int Int

data Tree = Leaf | Node Tree Int Tree

perimeter shape = case shape of
  Point -> 0
  Circle r -> 6 * r
  Rect w h -> 2 * (w + h)

insert x Leaf = Node Leaf x Leaf
insert x (Node left y right)
  | x < y = Node (insert x left) y right
  | otherwise = Node left y (insert x right)

sumTree tree = case tree of
  Leaf -> 0
  Node left x right -> sumTree left + x + sumTree right

third (_ : _ : x : _) = x
third _ = 0

classify n = case n of
  0 -> 100
  1 -> 101
  _ | n < 0 -> 200
    | otherwise -> 300

main = do
  print (perimeter Point)
  print (perimeter (Circle 7))
  print (perimeter (Rect 3 9))
  let tree = insert 8 (insert 2 (insert 5 (insert 1 Leaf)))
  print (sumTree tree)
  print (case tree of Node _ x _ -> x; Leaf -> 0)
  print (third [4,5,6,7])
  print (third [4])
  print (map classify [-2,0,1,9])
  print ((\(x, y) -> x * 10 + y) (3,4))
