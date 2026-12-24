{-# LANGUAGE ForeignFunctionInterface #-}
-- The only compiler I/O that needs a different implementation at stage 0.
module Uhs.Host where

import System.Cmd (system)
import System.Directory (doesFileExist)
import System.Environment (getArgs, lookupEnv)
import Foreign.C.Types (CInt(..))
import System.Exit (ExitCode(..))
import System.IO (stderr, hPutStr, hFlush, withFile, IOMode(WriteMode))

hostArgs :: IO [String]
hostArgs = getArgs

hostRead :: String -> IO String
hostRead = readFile

hostExists :: String -> IO Bool
hostExists = doesFileExist

hostWriteChunks :: String -> [String] -> IO ()
hostWriteChunks path chunks = withFile path WriteMode (\h -> mapM_ (hPutStr h) chunks)

hostError :: String -> IO ()
hostError = hPutStr stderr

-- MicroHs 0.16 reports exitFailure through its uncaught exception handler.
-- Avoid re-entering that evaluator after rendering an ordinary diagnostic.
foreign import ccall "exit" cExit :: CInt -> IO ()

hostExit :: IO ()
hostExit = hFlush stderr >> cExit 1

hostEnv :: String -> IO String
hostEnv name = fmap (maybe "" id) (lookupEnv name)

hostCommand :: String -> IO Bool
hostCommand command = do
  result <- system command
  case result of
    ExitSuccess -> return True
    ExitFailure _ -> return False
