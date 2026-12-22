module Algorithms where

take n xs = if n <= 0 then [] else case xs of
  [] -> []
  y:ys -> y : take (n - 1) ys

drop n xs = if n <= 0 then xs else case xs of
  [] -> []
  _:ys -> drop (n - 1) ys

splitAt n xs = (take n xs, drop n xs)

zipWith f xs ys = case xs of
  [] -> []
  x:xs' -> case ys of
    [] -> []
    y:ys' -> f x y : zipWith f xs' ys'

insert x xs = case xs of
  [] -> [x]
  y:ys -> if x <= y then x : y : ys else y : insert x ys

insertionSort xs = case xs of
  [] -> []
  x:rest -> insert x (insertionSort rest)

merge xs ys = case xs of
  [] -> ys
  x:rest -> case ys of
    [] -> xs
    y:rest' -> if x <= y
      then x : merge rest ys
      else y : merge xs rest'

mergeSort xs = case xs of
  [] -> []
  [x] -> [x]
  _ -> case splitAt (length xs `div` 2) xs of
    (left, right) -> merge (mergeSort left) (mergeSort right)

quickSort xs = case xs of
  [] -> []
  x:rest -> quickSort (filter (\y -> y <= x) rest)
    ++ [x] ++ quickSort (filter (\y -> y > x) rest)

last xs = case xs of
  [] -> error "last: empty list"
  [x] -> x
  _:rest -> last rest

foldlStrict f z xs = case xs of
  [] -> z
  x:rest -> let next = f z x in seq next (foldlStrict f next rest)

any p xs = case xs of
  [] -> False
  x:rest -> if p x then True else any p rest

all p xs = case xs of
  [] -> True
  x:rest -> if p x then all p rest else False

primes = sieve [2..]
  where
    sieve xs = case xs of
      p:rest -> p : sieve (filter (\x -> x `mod` p /= 0) rest)

fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

data LookupResult a = Missing | Found a

lookup key entries = case entries of
  [] -> Missing
  (k, v):rest -> if key == k then Found v else lookup key rest

input = [17, 3, 29, 11, 5, 23, 7, 19, 2, 13]
sorted = mergeSort input

main = do
  print (head (insertionSort input))
  print (last (insertionSort input))
  print (foldr (+) 0 (insertionSort input))
  print (head sorted)
  print (sorted !! 4)
  print (last sorted)
  print (foldr (+) 0 sorted)
  print (quickSort input !! 5)
  print (foldr (*) 1 (take 5 sorted))
  print (take 20 primes !! 19)
  print (length (take 100 primes))
  print (fibs !! 40)
  print (foldlStrict (+) 0 [1..100000])
  print (any (> 20) sorted)
  print (all (>= 2) sorted)
  print (case lookup 7 (zipWith (\x i -> (x, i)) input [0..]) of
    Missing -> -1
    Found i -> i)
  print (case lookup 99 (zipWith (\x i -> (x, i)) input [0..]) of
    Missing -> -1
    Found i -> i)
