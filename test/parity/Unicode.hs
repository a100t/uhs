module Unicode where

import Data.Char (isSpace,isDigit,toLower,toUpper,ord)

main = do
  let sample = "Az9\x3bb\x03a3\x1e9e\x130\x10400\x10428\x10429\x10ffff"
  print (map (ord . toLower) sample)
  print (map (ord . toUpper) sample)
  print (map isSpace "\t\n\r \x85\xa0\x2000\x200b\x2028\x202f\x3000")
  print (map isDigit "a09\x661")
