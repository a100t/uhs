module Processes where

import System.Environment
import System.Exit
import System.Process
import System.IO
import System.IO.Error (catchIOError)

main = do
  args <- getArgs
  case args of
    ["quiet"] -> exitWith (ExitFailure 7)
    "child":xs -> do
      print xs
      value <- lookupEnv "UHS_CHILD_TEST"
      hPutStrLn stderr (maybe "absent" id value)
      line <- getLine
      putStrLn (reverse line)
    _ -> parent

parent = do
  exe <- getExecutablePath
  let args = ["child", "", "two words", "a&b", "trailing\\", "embedded\"quote", "\\\"", "100%"]
  (Just input,Just out,Just err,p) <- createProcess (proc exe args)
    { env = Just [("UHS_CHILD_TEST","from=parent")], std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe }
  hPutStrLn input "abc"
  hClose input
  status <- waitForProcess p
  again <- waitForProcess p
  print (status == again)
  print status
  hGetContents out >>= putStr
  hGetContents err >>= putStr
  rawSystem exe ["quiet"] >>= print
  catchIOError (rawSystem "missing-uhs-test-command-778AD7" [] >> putStrLn "unexpected success")
    (\_ -> putStrLn "spawn failed")
