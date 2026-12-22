module ReadLineProbe where
import Platform.ReadLine
import Common.ColorScheme
import Syntax.Highlight (highlightInput)
import System.Console.Isocline (pre)

main = do
  print (pre "red" "[x]")
  print (not (null (highlightInput defaultColorScheme "val x = 1")))
  line <- readLineEx defaultColorScheme ["."] ["name"] [] "" (return ())
  putStrLn (maybe "eof" id line)
