module HandleIO where

import System.IO
import System.IO.Error
import Data.IORef

main = do
  catchIOError (openFile "missing" ReadMode >> print False) (print . isDoesNotExistError)
  withBinaryFile "bytes" WriteMode (\h -> hPutStr h "\0\r\n\255" >> hFlush h)
  bytes <- withBinaryFile "bytes" ReadMode hGetContents'
  print (map fromEnum bytes)
  writeFile "sample" "ab\n"
  appendFile "sample" "cd"
  withFile "sample" ReadMode (\h -> do
    hIsEOF h >>= print
    hGetLine h >>= putStrLn
    hGetChar h >>= print
    hGetLine h >>= putStrLn
    hIsEOF h >>= print
    catchIOError (hGetChar h >> print False) (print . isEOFError))
  saved <- newIORef stdout
  catchIOError (withFile "cleanup" WriteMode (\h -> do
    writeIORef saved h
    hPutStr h "flushed"
    ioError (userError "closed"))) (putStrLn . ioeGetErrorString)
  old <- readIORef saved
  hIsClosed old >>= print
  catchIOError (hPutStr old "no") (\_ -> putStrLn "caught")
  readFile "cleanup" >>= putStrLn
  writeFile "long" (map (\_ -> 'x') [1..20000])
  h <- openFile "long" ReadMode
  text <- hGetContents h
  hIsOpen h >>= print
  hIsClosed h >>= print
  print (length text)
  hIsClosed h >>= print
