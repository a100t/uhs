module NameProbe where

import Common.Name
import Lib.PPrint (pretty,asString)

main = do
  let nm = newLocallyQualified "demo/lib" "inner" "worker"
      other = newLocallyQualified "DEMO/LIB" "Inner" "Worker"
  putStrLn (showPlain nm)
  putStrLn (asString (pretty nm))
  print (nm == other, compare nm other == EQ, nameCaseEqual nm other)
  print (readTupled (showTupled nm) == nm)
  putStrLn (asciiEncode False "a-b+c")
  putStrLn (showBinary 8 37)
  putStrLn (showHexFloat 212.21)
  putStrLn (showHexFloat (-0.0))
