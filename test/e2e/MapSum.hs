module MapSum where

score :: Int -> Int
score x = x * x - 3 * x + 7

main = print (foldr (+) 11 (map score [1..500000]))
