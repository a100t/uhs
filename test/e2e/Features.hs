module Features where

data Maybe a = Nothing | Just a

add x y = x + y
inc = add 1
fact n = if n == 0 then 1 else n * fact (n - 1)
sum' xs = case xs of
  [] -> 0
  x : rest -> x + sum' rest
fromMaybe d Nothing = d
fromMaybe _ (Just x) = x
absolute x
  | x < 0 = negate x
  | otherwise = x
applyTwice f x = f (f x)
local n = let step x = x + n
              base = step 10
          in step base
even' n = if n == 0 then True else odd' (n - 1)
odd' n = if n == 0 then False else even' (n - 1)
whereDouble x = y + y
  where y = x + 1
localLoop n = let count x = if x == 0 then 0 else 1 + count (x - 1)
              in count n

main = do
  print (fact 10)
  print (fromMaybe 0 (Just 42))
  print (fromMaybe 0 Nothing)
  print (absolute (-9))
  print (applyTwice inc 10)
  print (local 5)
  print (sum' (map (add 2) [1..5]))
  print (foldr (+) 0 [1..100])
  print (sum' (filter (\x -> x `mod` 2 == 0) [1..10]))
  print (sum' [x * x | x <- [1..5], x > 2])
  print (fst (10, 20))
  print (snd (10, 20))
  print ((\(x, y) -> x + y) (3, 4))
  print (head (map inc [1..]))
  print (length (filter (\x -> x > 50) [1..100]))
  print (even' 20)
  print (odd' 20)
  print (whereDouble 10)
  print (localLoop 100)
  print (sum' [1, 3..9])
  print ((add 1 . add 2) 10)
  print (flip (-) 10 3)
  print (1.0 / 4.0)
  print (2 < 3)
  print ("abc" == "abc")
  print (head (reverse [1..5]))
  print (length ([1..4] ++ [5..8]))
  putStrLn (show (1 + 2))
  putChar 'x'
  putChar '\n'
  putStrLn "done"
