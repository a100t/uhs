module Parsing where
import Text.Parsec
import Text.Parsec.Pos (newPos)

run :: Parsec String Int String -> String -> IO ()
run p input = case runParser ((,) <$> p <*> getState) 0 "file" input of
  Left err -> print (sourceLine (errorPos err),sourceColumn (errorPos err))
  Right result -> print result

main = do
  let a = do { modifyState (+1); string "ab" }
      b = do { modifyState (+7); string "ac" }
  run (a <|> b) "ac"
  run (try a <|> b) "ac"
  run (lookAhead a >> anyChar >> many anyChar) "abc"
  run (many letter) "x2"
  run (spaces >> many1 letter) "\n\t3"
  run (sepEndBy digit (char ',') >>= (\s -> eof >> return s)) "1,2,3,"
  run (try (string "if" >> notFollowedBy alphaNum >> return "yes") <|> many letter) "iffy"
  let t = token show (\x -> newPos "stream" 2 x) (\x -> if x<5 then Just x else Nothing)
  case runParser (many1 t) True "tokens" [3,4,8] of
    Left e -> putStrLn (show e)
    Right xs -> print xs
  case parse (many t >> getPosition) "" [1,2,7] of
    Left e -> putStrLn (show e)
    Right p -> print (sourceLine p,sourceColumn p)
