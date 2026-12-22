module RatioClock where

import Data.Ratio
import Data.Time

picoseconds :: DiffTime -> Integer
picoseconds t = numerator (toRational t * 1000000000000)

main = do
  let x = 86399999999999999
      t = picosecondsToDiffTime x
      a = UTCTime (ModifiedJulianDay 60000) t
      b = UTCTime (ModifiedJulianDay 60001) (secondsToDiffTime 0)
  print (picoseconds t)
  print (toRational t)
  print (diffUTCTime a b)
  print (diffUTCTime b a)
  print (diffUTCTime a a)
  let p = (123456789123 % 9876543211) :: Rational
      q = (9876543211 % 123456789123) :: Rational
  print (p*q)
  print (denominator (p*q))
  print ((6 % (-4)) :: Rational)
  print (toRational (4 :: Int) * (3 % 8))
