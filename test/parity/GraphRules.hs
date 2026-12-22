module GraphRules where

-- Non-strict arguments, shared uses, overloaded names and a failed rule
-- must behave exactly as in the unoptimized program.
discard :: Int -> Int -> Int
discard x y = y
twice :: Int -> Int
twice x = x + x
pair :: Int -> Int -> (Int,Int)
pair x y = (x,y)

main = do
  print (discard undefined 7, fst (pair 3 undefined))
  print (twice (3*7), (\x -> x+5) (7::Int))
  print (map (const True) (map (error "forced") [1..4::Int]))
  print (null (map undefined [True]),head (False:undefined))
  print (length (map id (map undefined [1..12::Int])))
  print (flip (-) 4 (19::Int), (negate . twice) 4)
  let f x = x*3-9+2
      g y = (y `mod` 7) `mod` 7
  print (map (g . f) [-15,0,1,14,63::Int])
  let map x y = x - y
  print (map (9::Int) 3)
