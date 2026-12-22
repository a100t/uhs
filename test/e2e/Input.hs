module Input where

main = do
  putStrLn "input"
  name <- getLine
  putStrLn ("hello " ++ name)
  ch <- getChar
  putChar ch
  putChar '\n'
