module Main where

mix :: Integer -> Integer -> Integer
mix n x
  | n <= 0 = x
  | otherwise = let y = (x * 48271 - n) `mod` 2147483647
                in seq y (mix (n-1) y)

series :: Integer -> Integer -> Integer
series 0 v = v
series i v = let v1 = (v * 13 + i) `mod` (2^139 - 1)
             in seq v1 (series (i-1) v1)

main = do
  c <- getChar
  let n = toInteger (fromEnum c)
  print (mix (n*40000) (3-n),series (n*200) (2^130))
