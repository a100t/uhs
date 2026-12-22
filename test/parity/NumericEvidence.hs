module NumericEvidence where

digitsToNum base digits = foldl (\n c -> n * base + fromIntegral (fromEnum c - 48)) 0 digits

parseNum :: Num a => String -> a
parseNum ('-':s) = negate (digitsToNum 10 s)
parseNum s = digitsToNum 10 s

offset :: (Ord a, Num a) => a -> a -> a
offset x y = if x < y then x + y else x - y

main = do
  let n = "123456789012345678901234567890"
  print (parseNum n :: Integer)
  print (parseNum n :: Int)
  print (offset (parseNum n) (parseNum "1") :: Integer)
  print (parseNum "-1234" :: Double)
  print (encodeFloat (parseNum "125") (-3) :: Double)
  print (encodeFloat (2^1100) (-1100) :: Float)
  print (read "-1.25e-4" :: Double)
  print ((reads :: ReadS Float) "-1.2e+3x")
