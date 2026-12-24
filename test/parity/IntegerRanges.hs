module IntegerRanges where

spanOf :: Integer -> Integer -> [Integer]
spanOf x y = [x..y]

fixed :: [Integer]
fixed = [9223372036854775806..9223372036854775810]

main = do
  let hi = 2^63 :: Integer
      big = 2^142 + 13 :: Integer
  print fixed
  print (spanOf (hi-2) (hi+3),spanOf (negate big) (3-big))
  print (take 5 [hi-2..],take 5 [big,big-3..])
  print [big,big-5..big-16]
  print [big,big+5..big+16]
  print [big,big-1..big+2]
  print (take 3 [hi,hi..hi], [hi,hi..hi-1])
  print (sum ([1..15] :: [Integer]))
  print (take 3 [maxBound-1..] :: [Int],['q','s'..'z'])
