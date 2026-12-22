-- Make an ASCII URL slug from an article headline.
main :: IO ()
main = do
  title <- getLine
  putStrLn (slug title)

slug :: String -> String
slug title = case build False title of
  [] -> "untitled"
  url -> url
  where
    build _ [] = []
    build started (c:rest)
      | c >= 'A' && c <= 'Z' = lower c : build True rest
      | c >= 'a' && c <= 'z' = c : build True rest
      | c >= '0' && c <= '9' = c : build True rest
      | otherwise = case build False rest of
          [] -> []
          more -> if started then '-' : more else more
    lower c = toEnum (fromEnum c + fromEnum 'a' - fromEnum 'A')
