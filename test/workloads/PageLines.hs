module Main where

-- Count wrapped lines of comma-separated decimal readings, including
-- negative values and a partial last line.
layout :: Int -> Int -> Int -> Int -> Int
layout width n column rows
  | n == 0 = rows
  | otherwise =
      let text = show (n * (n - 31415))
          end = column + length text
      in if end > width
         then let next = rows+1 in next `seq` layout width (n-1) (length text+1) next
         else layout width (n-1) (end+1) rows

main = do
  c <- getChar
  let n = fromEnum c
  print (layout (42+n `mod` 37) (n*500) 0 1)
