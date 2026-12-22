module PrettyProbe where

import Lib.PPrint
import Lib.Printer
import Common.ColorScheme
import Common.Failure (raiseIO,catchIO)
import System.IO (stdout)

data Notice = Notice String

instance Pretty Notice where
  pretty (Notice s) = text s

main = do
  let doc = text "Koka" <+> text "document"
  putStrLn (asString doc)
  print (doc == text "Koka document")
  print (doc /= text "other")
  putStrLn (show doc)
  withMonoPrinter stdout (\p -> writePrettyLn p doc)
  putPretty (['a','b'], True)
  putStrLn ""
  let scheme = readColorFlags " error=BLue;warning=red" defaultColorScheme
  print (colorError scheme == Blue && colorWarning scheme == Red)
  catchIO (raiseIO "caught by Koka") putStrLn
  putStrLn (asString (prettyList [Notice "one",Notice "two"]))
