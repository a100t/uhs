-- Read a name, a department, then the queue symbol on separate lines.
-- The printer has a 12-character name field.

badgeName :: String -> String
badgeName name
  | null name = "Guest"
  | length name > 12 = short 11 name ++ "…"
  | otherwise = name
  where
    short 0 _ = []
    short _ [] = []
    short n (x:xs) = x : short (n - 1) xs

main :: IO ()
main = do
  name <- getLine
  department <- getLine
  queue <- getChar
  putStrLn (badgeName name ++ " / " ++ department)
  putStr "Queue: "
  putChar queue
  putChar '\n'
