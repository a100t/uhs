module WideFields where
import qualified Modules.LargeRecord as R
build x = R.Wide x 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20
            21 22 23 24 25 26 27 28 29 30 31 32 33 34 35 36 37 38 39 40
            41 42 43 44 45 46 47 48 49 50 51 52 53 54 55 56 57 58 59 60 61 62 63 64
main = do
  let p = build 1
      x = p (sum [1..1000]) undefined
      y = x { R.first = R.high x, R.high = R.a33 x + R.a64 x }
  case y of
    R.Wide {R.first = a, R.high = b} -> print (a,b,R.first x)
