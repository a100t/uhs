module Io where

later = putStrLn "delayed action"

main = do
  putStrLn "before"
  later
  putStrLn "input"
  name <- getLine
  putStrLn ("hello " ++ name)
  ch <- getChar
  putChar ch
  putChar '\n'
  value <- return (6 * 7)
  print value
  putStr "tail"
  putChar '\n'
