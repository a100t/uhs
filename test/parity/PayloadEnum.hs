module PayloadEnum where
import Data.Char
data Token = Num Int | Name String
instance Enum Token where
  fromEnum (Num n) = n
  fromEnum (Name s) = length s
  toEnum n = Num (n+1)
main = do
  let advance c = toEnum (fromEnum c + 1)
  putStrLn (map advance "abc")
  print (map fromEnum [Num 17,Name "foo",toEnum 9])
  print (map isLower "aAz\955\x3A9")
  print (map isLetter "x5\x3A9!")
  print (map digitToInt (filter isHexDigit "bXZ0F2"))
