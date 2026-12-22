module StrictRightFold where

data Total = Total !Int

reduce :: Int -> Int -> Total -> Total
reduce k x (Total y) = Total (x*k - y)

early :: Int -> Total -> Total
early 0 _ = Total 42
early x (Total y) = Total (y+x)

get (Total n) = n
main = do
  print (get (foldr (reduce 3) (Total 8) [1..30000]))
  print (get (foldr early undefined (0:undefined)))
  print (foldr undefined (55::Int) ([]::[Bool]))
