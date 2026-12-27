module LiteralOrder where

import Control.Exception

data Fault = Fault Int deriving Show
instance Exception Fault

observe :: Bool -> IO ()
observe b = catch (evaluate b >>= print) (\(Fault n) -> print n)

-- Check ordinary Boolean values as well as comparisons in branch position.
orders :: String -> [Bool]
orders x = [x == "ab",x /= "ab",x < "ab",x <= "ab",x > "ab",x >= "ab",
            "ab" == x,"ab" /= x,"ab" < x,"ab" <= x,"ab" > x,"ab" >= x]

classify :: String -> Int
classify s | s == "" = 0
           | s < "A\0\x3bb" = 1
           | "A\0\x3bb" >= s = 2
           | s == "A\0\x3bb\x1f680" = 3
           | s /= "\"??/\\\t\n" = 4
           | otherwise = 5

known :: String -> Bool
known s = s `elem` ["a","ab","abc","\0\x10ffff"]

outside :: String -> Bool
outside s = s `notElem` ["", "a", "ab", "abc", "b", "x", "y", "z"]

longer :: String -> Bool
longer s = s `elem` ["a", "b", "c", "d", "e", "f", "g", "h", "i"]

mixed :: String -> String -> Bool
mixed s t = s `elem` ["a",t,"b"]

starts :: String -> Bool
starts s = take 2 s == "ab"

wide :: String -> Bool
wide s = "\0\x1f680" == take 2 s

empty :: String -> Bool
empty s = take 0 s == ""

same :: String -> String -> Bool
same a b = a == b

main = do
  let samples = ["","a","aa","ab","abc","b","\0\x10ffff"]
      broken = throw (Fault 11) :: String
      bad = throw (Fault 22) :: Char
      extra = 'a':'b':bad:broken
      escapes = "\"??/\\\t\n"
  print (map orders samples)
  print (map known samples)
  print (map outside samples,map longer ["a","i","j"])
  print (map classify ["","A","A\0","A\0\x3bb","A\0\x3bb\x1f680","Z",escapes])
  print (escapes == "\"??/\\\t\n", reverse "\x1f680\0" == "\0\x1f680")
  observe (extra > "ab")
  observe ("ab" >= extra)
  observe ("" < (bad:broken))
  observe (('a':broken) == "a")
  observe ((bad:broken) == "x")
  observe (('x':broken) /= "xyz" && False)
  observe (('x':broken) < "z")
  observe (repeat 'a' > "aaa")
  observe (known ('z':broken))
  observe (known ('a':'b':broken))
  observe (outside ('q':broken))
  observe (mixed "a" broken)
  observe (mixed "b" broken)
  observe (broken `elem` [])
  print (map starts samples,map wide samples)
  observe (starts ('a':'b':broken))
  observe (wide ('\0':'\x1f680':broken))
  observe (starts ('a':broken))
  observe (take 1 extra == "ab")
  observe (take 3 extra == "ab")
  observe (empty broken)
  observe (same ('a':broken) ('z':broken))
  observe (same (map head ["a","b"]) "ab")
  print ([minBound,0,maxBound::Int] == reverse [maxBound,0,minBound])
  let nan = 0 / 0 :: Double
  print ([nan] == [nan])
  let elem _ _ = False
      take _ _ = "other"
  print (elem "a" ["a","b"])
  observe (take 2 "ab" == "ab")
