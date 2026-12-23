module PredicateDemand where

factor :: Int -> Int
factor k = if k <= 0 then 3 else 7 * factor (k-1)

accept :: Int -> Int -> Int -> Bool
accept x bound i
  | i >= bound = True
  | otherwise =
      let size = factor i
          d = if x < i then i-x else x-i
          r = bound-i
      in if size < x || (d /= r && d < 0) then False else accept x bound (i+1)

skip :: Int -> Int -> Int -> Bool
skip n x y
  | n < 0 = False
  | otherwise =
      let q = x `quot` y
      in if y == 0 || q < n then True else skip (n-1) y x

-- Moving the loop-invariant call or the division before the first
-- decision would either diverge or raise an error on these inputs.
spin :: Int -> Int
spin n = if n == 0 then 1 else spin (n+1)

ignore :: Int -> Int -> Bool
ignore n a = let k = spin a in if n < 0 || k == 2 then True else ignore (n-1) a

later :: Int -> Int -> Bool
later n a =
  let q = n `div` a
      r = q+1
      s = r+r
  in if a == 0 || s < n then True else if n <= 0 then False else later (n-1) a

first :: Int -> Int -> Int -> Bool
first i x y = if i <= 0 then False else
  let q = x `div` y
      r = y+1
  in if q == 2 || (y /= 0 && q == r) then True else first (i-1) x r

main = do
  print [accept x 8 0 | x <- [-1,0,1,3,9,100::Int]]
  print (accept undefined 3 4,skip 5 41 0,ignore (-2) 9)
  print (first 1000 25 1,first 0 undefined 0,skip (-1) 0 undefined)
  print (later 7 0,later 7 2)
