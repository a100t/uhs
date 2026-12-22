module ParseProbe where

import Common.Error
import Common.Name (showPlain)
import Common.Range (stringToBString)
import Syntax.Parse (parseProgramFromString)
import Syntax.Syntax (programName,programDefs)

parse source = checkError (parseProgramFromString False True (stringToBString source) "example.kk")

main = do
  case parse "module example\nfun answer()\n  40 + 2\n" of
    Left errs -> error (show errs)
    Right (p,_) -> print (showPlain (programName p),length (programDefs p))
  case parse "module example\nfun answer( =\n" of
    Left (Errors errors) -> print (not (null errors))
    Right _ -> error "accepted invalid Koka syntax"
