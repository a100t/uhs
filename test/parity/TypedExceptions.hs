module TypedExceptions where

import Control.Exception
import System.IO.Error (catchIOError, ioeGetErrorString)
import qualified Modules.Problem as P

data Problem = Problem Bool deriving Show
instance Exception Problem

wrong :: Problem -> IO ()
wrong _ = putStrLn "caught wrong type"

report :: SomeException -> IO ()
report e = do
  putStrLn (displayException e)
  print e
  case fromException e of
    Just (P.Problem n msg) -> print (n,msg)
    Nothing -> putStrLn "missing payload"

main = do
  let problem = P.Problem (-7) "failed"
  catch (catchIOError (catch (finally (throwIO problem) (putStrLn "cleanup")) wrong)
         (putStrLn . ioeGetErrorString)) report
  result <- try (throwIO (Problem True)) :: IO (Either Problem Int)
  case result of
    Left e -> print e
    Right n -> print n
  ok <- try (return 42) :: IO (Either P.Problem Int)
  print (either (const 0) id ok)
  catch (throwIO (toException (Problem False))) (\(Problem b) -> print b)
  catch (ioError (userError "native")) (putStrLn . ioeGetErrorString)
  catch (catch (throwIO (Problem True)) (\(Problem _) -> throwIO problem)) report
  catch (throwIO (P.Problem 8 undefined)) (\(P.Problem i _) -> print i)
  catches (throwIO problem) [Handler wrong, Handler report]
  catches (throwIO (ErrorCall "handled")) [Handler (\(ErrorCall s) -> putStrLn s), Handler report]
  catches (ioError (userError "native")) [Handler wrong, Handler (putStrLn . ioeGetErrorString), Handler report]
