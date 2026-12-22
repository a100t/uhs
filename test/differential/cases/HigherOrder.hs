module HigherOrder where

apply f x = f x
twice f x = f (f x)
compose3 f g h x = f (g (h x))

main = do
  print (apply (\x -> x + 9) 4)
  print (twice (\x -> x * 3) 2)
  print (flip (-) 10 3)
  print ((\f x -> f x x) (+) 5)
  print ((\x -> x + 1) $ 41)
  print ((\x -> x + 1) 41)
  print (map ((+) 3) [1..5])
  print (filter (\x -> x > 3) (map (\x -> x * 2) [1..6]))
  print (compose3 (\x -> x + 1) (\x -> x * 2) (\x -> x - 3) 8)
  print ((\x -> x + 2) . (\x -> x * 5) $ 4)
  print (foldr (+) 0 (map (\x -> x * x) [1..10]))
