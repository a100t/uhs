module Main where

-- Reconstruct a signed value from bins of varying width. Exercise both
-- division conventions and a runtime-dependent number of refinements.
refine :: Int -> Int -> Int
refine 0 x = x
refine width x =
  let whole = x `quot` width
      frac = x `mod` width
      next = if frac+frac < width then whole-frac else whole+frac
  in next `seq` refine (width-1) next

sample :: Int -> Int -> Int
sample i total = if i <= 0 then total else
  let v = refine (1 + i `mod` 19) (i*193-7000021)
      t = 17*total + v
  in t `seq` sample (i-1) t

main = do
  c <- getChar
  print (sample (fromEnum c*600) 11)
