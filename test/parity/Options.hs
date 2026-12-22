module Options where
import System.Console.GetOpt
import System.Info
import System.Directory
import Control.Concurrent

options = [Option "a" ["alpha"] (NoArg "A") "first",
           Option "" ["all"] (NoArg "all") "second",
           Option "v" ["value"] (ReqArg id "N") "count",
           Option "f" ["file"] (OptArg (maybe "none" id) "FILE") "input"]
main = do
  print (getOpt Permute options ["x","-av12","--file=path","-f","--","-a"])
  print (getOpt RequireOrder options ["--alph","x","-a"])
  print (getOpt (ReturnInOrder id) options ["x","-a","--","z"])
  print (getOpt Permute options ["--bad","--a","-v"])
  putStr (usageInfo "help" options)
  print (os,arch)
  getTemporaryDirectory >>= doesDirectoryExist >>= print
  me <- myThreadId
  child <- newEmptyMVar
  tid <- forkIO (myThreadId >>= putMVar child)
  who <- takeMVar child
  print (tid == who,me /= who)
