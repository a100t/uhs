module Main where

import Data.Char (toUpper)

-- Reuse a report heading and a ruler across rows of different widths.
-- A short preview and the full report share their first few rows.
report :: String -> String -> Int -> String
report label ruler n = concatMap row [1..n]
  where
    row i = label ++ show i ++ " | " ++ take (i `mod` 51) ruler ++ "\n"

main = do
  c <- getChar
  let label = "station " ++ [c] ++ " measurement: "
      ruler = take 51 (cycle [c,'.','-'])
      page = report label ruler (fromEnum c * 70)
  putStrLn (map toUpper (take 40 page))
  print (length page,length (filter (== c) page),take 10 (reverse page))
