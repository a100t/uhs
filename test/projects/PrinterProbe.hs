module PrinterProbe where

import Lib.Printer
import System.IO (stdout)
import qualified Data.Text as T

main = withMonoPrinter stdout (\p -> do
  writeLn p "Koka printer"
  writeTextLn p (T.pack "packed text")
  flush p)
