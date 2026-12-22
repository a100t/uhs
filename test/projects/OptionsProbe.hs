module OptionsProbe where
import Compile.Options
import qualified Type.Pretty as TP

main = do
  (initial,mode) <- getOptions "--version"
  let changed = initial { verbose = 4, showKinds = True, maxErrors = 17 }
  print (case mode of { ModeVersion -> True; _ -> False })
  print (verbose changed,maxErrors changed,TP.showKinds (prettyEnvFromFlags changed))
  print (length (flagsHash changed))
