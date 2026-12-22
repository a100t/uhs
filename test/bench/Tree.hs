module Tree where

fib :: Int -> Int
fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)

main = do
  c <- getChar
  print (fib (fromEnum c - 45))
