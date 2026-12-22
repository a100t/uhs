module ErrorProbe where

import Control.Applicative ((<|>))
import Control.Exception (throwIO,catch)
import Lib.PPrint (text,asString,pretty)
import Common.File (relativeToPath,findMaximalPrefixPath)
import Common.Range
import Common.Error

work :: Error Int Int
work = do
  warningMsg (warningMessage rangeNull (text "warning"))
  x <- setPartial (Just 17) (ok 40)
  pure (x + 2)

report :: Errors -> IO ()
report errs = putStrLn (show errs)

main = do
  putStrLn (relativeToPath "demo" "demo/main.kk")
  print (maybe ("","") id (findMaximalPrefixPath ["src","src/lib"] "src/lib/a.kk"))
  let src = Source "demo/main.kk" (stringToBString "hello\nsecond line")
      a = makePos src 0 1 1
      b = posMoves8 a (stringToBString "hello")
      range = makeRange b a
      msg = errorMessageKind ErrType range (text "incompatible types")
  putStrLn (sourceFromRange range)
  putStrLn (showCompactRange (combineRanged msg range))
  putStrLn (asString (pretty msg))
  catch (throwIO (errorsSingle msg)) report
  case checkPartial work of
    Right (x,Errors ws,Just p) -> print (x,length ws,p)
    _ -> error "missing warning or partial result"
  let retry = errorMsgPartial msg (Just 7) <|> (pure (+1) <*> ok (11 :: Int))
  case checkPartial retry of
    Right (x,Errors ws,Just p) -> print (x,length ws,p)
    _ -> error "missing fallback result"
  case checkError (fail "failed" :: Error Int Int) of
    Left (Errors es) -> print (length es)
    _ -> error "expected error"
