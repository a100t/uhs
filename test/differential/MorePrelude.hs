module MorePrelude where

take n xs = if n <= 0 then [] else case xs of
  [] -> []
  y:ys -> y : take (n-1) ys

drop n xs = if n <= 0 then xs else case xs of
  [] -> []
  _:ys -> drop (n-1) ys

splitAt n xs = (take n xs, drop n xs)

zip xs ys = case xs of
  [] -> []
  x:xs' -> case ys of
    [] -> []
    y:ys' -> (x, y) : zip xs' ys'

zipWith f xs ys = case xs of
  [] -> []
  x:xs' -> case ys of
    [] -> []
    y:ys' -> f x y : zipWith f xs' ys'

iterate f x = x : iterate f (f x)

repeat x = x : repeat x

replicate n x = take n (repeat x)

elem x xs = case xs of
  [] -> False
  y:ys -> if x == y then True else elem x ys

notElem x xs = not (elem x xs)

maximum xs = case xs of
  [] -> error "maximum: empty list"
  [x] -> x
  x:xs' -> max x (maximum xs')

minimum xs = case xs of
  [] -> error "minimum: empty list"
  [x] -> x
  x:xs' -> min x (minimum xs')

lines s = case s of
  [] -> []
  _ -> case break (== '\n') s of
    (l, []) -> [l]
    (l, _:r) -> l : lines r

words s = case dropWhile isSpace s of
  [] -> []
  s' -> case break isSpace s' of
    (w, r) -> w : words r

isSpace c = c == ' ' || c == '\t' || c == '\n'

unlines xs = case xs of
  [] -> ""
  l:ls -> l ++ "\n" ++ unlines ls

unwords xs = case xs of
  [] -> ""
  [w] -> w
  w:ws -> w ++ " " ++ unwords ws

break p xs = case xs of
  [] -> ([], [])
  x:xs' -> if p x then ([], x:xs') else
    case break p xs' of
      (ys, zs) -> (x:ys, zs)

span p xs = case xs of
  [] -> ([], [])
  x:xs' -> if p x then
    case span p xs' of
      (ys, zs) -> (x:ys, zs)
    else ([], x:xs')

dropWhile p xs = case xs of
  [] -> []
  x:xs' -> if p x then dropWhile p xs' else x:xs'

takeWhile p xs = case xs of
  [] -> []
  x:xs' -> if p x then x : takeWhile p xs' else []

readInt s = case dropWhile (== ' ') s of
  '-':ds -> negate (readIntDigits ds)
  ds -> readIntDigits ds

readIntDigits ds = go ds 0
  where
    go chars acc = case chars of
      [] -> acc
      c:cs -> go cs (acc * 10 + fromEnum c - fromEnum '0')

ignore x = 42
ones = 1 : ones
nats = 0 : map (+ 1) nats

main = do
  print (length (take 3 [1..10]))
  print (foldr (+) 0 (take 3 [1..10]))
  print (head (drop 2 [1,2,3,4,5]))
  print (fst (splitAt 3 [1,2,3,4,5]) !! 2)
  print (head (snd (splitAt 3 [1,2,3,4,5])))
  print (fromEnum (snd (head (zip [1,2,3] ['a','b','c']))))
  print (foldr (+) 0 (zipWith (+) [1,2,3] [4,5,6]))
  print (take 5 (iterate (*2) 1) !! 4)
  print (foldr (+) 0 (take 3 (repeat 7)))
  print (length (replicate 4 9))
  print (foldr (+) 0 (replicate 4 9))
  print (elem 3 [1,2,3,4])
  print (elem 5 [1,2,3,4])
  print (notElem 3 [1,2,3,4])
  print (maximum [3,1,4,1,5])
  print (minimum [3,1,4,1,5])
  print (length (lines "a\nb\nc\n"))
  print (unwords (words "hello  world"))
  print (unlines ["a", "b", "c"])
  print (unwords ["hello", "world"])
  print (fst (break (== 'c') "abcdef"))
  print (snd (break (== 'c') "abcdef"))
  print (fst (span (\c -> c < 'c') "abcdef"))
  print (snd (span (\c -> c < 'c') "abcdef"))
  print (foldr (+) 0 (dropWhile (< 3) [1,2,3,4,5]))
  print (foldr (+) 0 (takeWhile (< 3) [1,2,3,4,5]))
  print (readInt "42")
  print (readInt "-5")
  print (ignore (error "ignored error"))
  print (const 42 (error "also ignored"))
  print (length (take 1000 ones))
  print (take 100 nats !! 99)
