module Reading where

parsePair :: String -> (Integer,Int)
parsePair s = (maybe 0 id (parse s),maybe 0 id (parse s))
  where
    parse :: Read a => String -> Maybe a
    parse input = case reads input of
      [(x,"")] -> Just x
      _ -> Nothing

main = do
  print (parsePair "0x123456789abcdef123456789abcd")
  print (parsePair "- 0o777")
  print (parsePair "12abc")
  print (reads " (-1234) tail" :: [(Integer,String)])
  print (read (show ("xyz\n","un\\usual","\955")) :: (String,String,String))
  print (read "(True, 87)" :: (Bool,Int))
