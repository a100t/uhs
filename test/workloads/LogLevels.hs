module Main where

-- Classify a recurring stream of log labels. Some entries are unknown,
-- and labels sharing a prefix may have different priorities.
priority :: String -> Int
priority label
  | label == "emergency" || label == "alert" = 5
  | label == "critical" || label == "error" = 4
  | label == "warning" = 3
  | label == "notice" || label == "info" = 2
  | "debug." <= label && label < "debug/" = 1
  | otherwise = 0

summarize :: Int -> [String] -> Int
summarize n [] = n
summarize n (label:rest) =
  let next = n * 17 + priority label
  in next `seq` summarize next rest

main = do
  c <- getChar
  let labels = words ("info warning debug.net error critical alert debug.1 notice "
                      ++ [c] ++ "nfo debug emergency info.extra warning")
  print (summarize 0 (take (fromEnum c * 500) (cycle labels)))
