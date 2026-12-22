module Uhs.Ratio where
import Uhs.PrimFloat

data Ratio a = Ratio !a !a
type Rational = Ratio Integer

numerator :: Ratio a -> a
numerator (Ratio x _) = x
denominator :: Ratio a -> a
denominator (Ratio _ y) = y

class Real a where { toRational :: a -> Rational }
instance Real Int where { toRational = ratioInt }
instance Real Integer where { toRational = ratioInteger }
instance Real Double where { toRational = ratioDouble }
instance Real Float where { toRational x = ratioDouble (float2Double x) }

ratioDouble :: Double -> Rational
ratioDouble x = let { n = binaryMantissa x; e = binaryExponent x } in
  if e < 0 then Ratio n (2 ^ negate e) else Ratio (n * (2 ^ e)) 1
ratioInteger :: Integer -> Rational
ratioInteger x = Ratio x 1
ratioInt :: Int -> Rational
ratioInt x = Ratio (toInteger x) 1
ratioOf :: Int -> Int -> Rational
ratioOf x y = ratioMake (toInteger x) (toInteger y)

ratioGcd :: Integer -> Integer -> Integer
ratioGcd x y = if y == 0 then abs x else ratioGcd y (rem x y)
ratioMake :: Integer -> Integer -> Rational
ratioMake x y
  | y == 0 = error "Ratio has zero denominator"
  | x == 0 = Ratio 0 1
  | otherwise = let { g = ratioGcd x y; a = quot x g; b = quot y g } in
      if b < 0 then Ratio (negate a) (negate b) else Ratio a b

ratioPlus, ratioMinus, ratioTimes, ratioDivide :: Rational -> Rational -> Rational
ratioPlus (Ratio a b) (Ratio c d) = ratioMake (a*d + c*b) (b*d)
ratioMinus (Ratio a b) (Ratio c d) = ratioMake (a*d - c*b) (b*d)
-- Cross-cancel to avoid constructing unnecessarily large products.
ratioTimes (Ratio a b) (Ratio c d) =
  let { g = ratioGcd a d; h = ratioGcd c b } in
  Ratio (quot a g * quot c h) (quot b h * quot d g)
ratioDivide (Ratio a b) (Ratio c d) = ratioMake (a*d) (b*c)
ratioNegative, ratioAbs :: Rational -> Rational
ratioNegative (Ratio x y) = Ratio (negate x) y
ratioAbs (Ratio x y) = Ratio (abs x) y
ratioCompare :: Rational -> Rational -> Ordering
ratioCompare (Ratio a b) (Ratio c d) = compare (a*d) (c*b)
ratioShow :: Rational -> String
ratioShow (Ratio a b) = showsPrec 8 a (" % " ++ showsPrec 8 b "")

-- Bounded arithmetic must wrap at each product/sum, not just after
-- reduction. In particular, comparing a/b to c/d uses Int cross products.
ratioIntI :: Int -> Ratio Int
ratioIntI x = Ratio x 1
ratioIntegerI :: Integer -> Ratio Int
ratioIntegerI x = Ratio (fromInteger x) 1
ratioFromI :: Rational -> Ratio Int
ratioFromI (Ratio a b) = ratioMakeI (fromInteger a) (fromInteger b)
ratioGcdI :: Int -> Int -> Int
ratioGcdI x y = if y == 0 then abs x else ratioGcdI y (rem x y)
ratioReduceI :: Int -> Int -> Ratio Int
ratioReduceI x y
  | y == 0 = error "Ratio has zero denominator"
  | otherwise = let g = ratioGcdI x y in Ratio (quot x g) (quot y g)
ratioMakeI :: Int -> Int -> Ratio Int
ratioMakeI x y = ratioReduceI (if y < 0 then negate x else x) (abs y)
ratioPlusI, ratioMinusI, ratioTimesI, ratioDivideI :: Ratio Int -> Ratio Int -> Ratio Int
ratioPlusI (Ratio a b) (Ratio c d) = ratioReduceI (a*d + c*b) (b*d)
ratioMinusI (Ratio a b) (Ratio c d) = ratioReduceI (a*d - c*b) (b*d)
ratioTimesI (Ratio a b) (Ratio c d) = ratioReduceI (a*c) (b*d)
ratioDivideI (Ratio a b) (Ratio c d) = ratioMakeI (a*d) (b*c)
ratioNegativeI, ratioAbsI :: Ratio Int -> Ratio Int
ratioNegativeI (Ratio x y) = Ratio (negate x) y
ratioAbsI (Ratio x y) = Ratio (abs x) y
ratioCompareI :: Ratio Int -> Ratio Int -> Ordering
ratioCompareI (Ratio a b) (Ratio c d) = compare (a*d) (c*b)
ratioShowI :: Ratio Int -> String
ratioShowI (Ratio a b) = showsPrec 8 a (" % " ++ showsPrec 8 b "")
