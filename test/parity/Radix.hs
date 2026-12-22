module Radix where
import Numeric
import GHC.Float (double2Float,float2Double)
import Data.Char

zero :: RealFloat a => a -> Bool
zero = check where check x = x == 0 && not (isNegativeZero x)

main = do
  print (zero (0::Float),zero (-0.0::Double),zero (0::Double))
  putStrLn (showIntAtBase 2 intToDigit (513 :: Int) " bits")
  putStrLn (showHex (65535 :: Int) "!")
  print (floatToDigits 2 (212.21 :: Double))
  print (floatToDigits 2 (0.0625 :: Double))
  print (floatToDigits 2 (0 :: Double))
  print (floatToDigits 10 (0.000245 :: Double))
  print (floatToDigits 10 (11000 :: Double))
  -- Use runtime input: GHC 9.8.4 -O2 folds the literal round trip
  -- differently from -O0. 'A' supplies the same 1.1 without that fold.
  c <- getChar
  let x = fromIntegral (ord c - 54) / 10.0
  print (float2Double (double2Float x))
  print (map isUpper "aA\x3A9\x4E00")
  print (map isAlpha "a3\x3BB\x4E00")
  print (map isAlphaNum "a\x660\x4E00.")
