module Workers where

data Pair a = Pair a a

-- Only a subset of the parameters is demanded on the cold paths.
pick n x = if n == 0 then 19 else x - 1
skip n x = if n <= 0 then 13 else skip (n-1) (x+3)
keep n x y = if n <= 0 then x else keep (n-1) x (y*2)

swaps n a b = if n <= 0 then a - b else swaps (n-1) b (a+1)
tree n = if n <= 1 then 1 else tree (n-1) - 2 * tree (n-2)
chain n = if n == 0 then 0 else let x = chain (n-1) + n in seq x (x+3)
diff a b = a - b
score x = x*x - x + 1
through f x = f x
makePair x = Pair (x+1)
unwrap (Pair a b) = a
onlyGuard x | otherwise = x + 3
factorial 0 = 1
factorial n = n * factorial (n-1)
classify x | x < 0 = 0 - x
           | x >= 100 = 100
           | otherwise = x + 1
fallThrough n acc | n < 0 = acc - 1
fallThrough 0 acc = acc
fallThrough n acc = fallThrough (n-1) (acc+n)
optional 0 _ = 42
optional n x = n + x

main = do
  print (pick 0 (error "unused branch"))
  print (skip 100 (error "unused accumulator"))
  print (keep 100 21 (error "unused argument"))
  print (swaps 99 11 (-3))
  print (tree 14)
  print (chain 50)
  print (through (diff 43) 9)
  print (through score 13)
  print (foldr (+) 5 (map score [(-50)..50]))
  print (unwrap (makePair 4 (error "unused field")))
  print (onlyGuard 17)
  print (factorial 10)
  print (classify (-5) + classify 11 + classify 120)
  print (fallThrough 10 20)
  print (fallThrough (-1) 20)
  print (optional 0 (error "wildcard must stay lazy"))
