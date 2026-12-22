{-# LANGUAGE NumericUnderscores #-}
module LargeLiterals where

unsigned :: Integer -> Int
unsigned i = fromInteger (0x10000000000000000 + i)

level :: (Char,Integer) -> String
level (c,0) = [c]
level (_,-1) = "last"
level (_,n) = show (n+1)

main = do
  let n = 12345678901234567890123456789012345678901234567890 :: Integer
      h = 0xFFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF :: Integer
  print (n,h,n*h)
  print (map level [('x',0),('y',-1),('z',h),('w',h-h)])
  print (0o2000000000000000000000 :: Integer)
  print (9223372036854775808 :: Integer, -9223372036854775808 :: Integer)
  print (unsigned (-17),unsigned (negate n))
  print (toInteger (minBound :: Int),toInteger (maxBound :: Int))
  print (minBound :: Bool,maxBound :: Ordering,fromEnum (maxBound :: Char))
  print (negate 18446744073709551616 == (-0x10000000000000000 :: Integer))
