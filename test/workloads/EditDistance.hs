module Main where

-- A row of the edit-distance table shares the preceding row. Keep each
-- new cost strict while threading the old diagonal through the traversal.
distance :: String -> String -> Int
distance xs ys = rows xs [0..length ys]
  where
    rows [] row = last row
    rows (x:more) (d:above) =
      let first = d+1
          next = first : cells x ys above d first
      in last next `seq` rows more next
    cells _ [] _ _ _ = []
    cells x (y:rest) (up:us) diag left =
      let sub = if x == y then diag else diag+1
          here = min sub (1 + min up left)
      in here `seq` (here : cells x rest us up here)

main = do
  c <- getChar
  let n = fromEnum c
      a = concat (replicate n (c : "trial"))
      b = concat (replicate (n+3) ("trail" ++ [c]))
  print (distance a b)
