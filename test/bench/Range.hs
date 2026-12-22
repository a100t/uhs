module Range where

score :: Int -> Int
score x = x * x - 3 * x + 7

main = do
  c <- getChar
  print (foldr (+) 11 (map score [1..fromEnum c * 25000]))
