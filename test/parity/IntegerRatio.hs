module IntegerRatio where
import Data.Ratio

big :: Integer
big = 2 ^ (1074 :: Int)

check :: Integer -> Integer -> IO ()
check n d = do
  print (quot n d,rem n d,div n d,mod n d)
  print (n == d * div n d + mod n d)

main = do
  let n = 7 ^ (85 :: Int) :: Integer
      d = 3 ^ (59 :: Int) :: Integer
  print (n*d,negate n,abs (negate n))
  check n d
  check (negate n) d
  check n (negate d)
  check (negate n) (negate d)
  check (negate d) (-31)
  print (fromInteger (n * d) :: Int)
  print (fromInteger (2^79+5) :: Double)
  print (fromInteger (2^24+3) :: Float)
  print (fromRational (1 % big) :: Double)
  print (fromRational (1 % (2*big)) :: Double)
  print (fromRational (3 % (2*big)) :: Double)
  print (fromRational (big % 1) :: Double)
  print (fromRational ((big+1) % (big-1)) :: Double)
  print (fromRational (16777217 % 16777216) :: Float)
  print (fromRational (16777219 % 16777216) :: Float)
  print (toRational (0.1 :: Double))
  print (toRational (0.1 :: Float))
  print (denominator (toRational (fromRational (1 % big) :: Double)) == big)
  print ((n % d) * (d % n))
