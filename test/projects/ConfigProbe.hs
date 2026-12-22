module ConfigProbe where
import qualified Platform.Config as Config
import qualified Platform.Var as Var
import qualified Platform.Runtime as Runtime
import qualified Platform.Console as Console

main = do
  cell <- Var.newVar Config.programName
  name <- Var.takeVar cell
  let suffix = Runtime.unsafePerformIO (return Config.sourceExtension)
  message <- Runtime.exCatch
    (Runtime.finally (ioError (userError "retry")) (Var.putVar cell (name ++ suffix)))
    return
  if message == "retry" then Var.takeVar cell >>= putStrLn else error "missing exception"
  putStrLn (Runtime.showHFloat 2.5 "!")
  path <- Console.getProgramPath
  print (length path >= 0)
