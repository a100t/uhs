module Loop where

mix :: Int -> Int -> Int
mix n acc = if n <= 0 then acc else
  let next = acc * 1664525 + 1013904223 + n
  in seq next (mix (n - 1) next)

main = do
  c <- getChar
  print (mix (fromEnum c * 500000) 42)
