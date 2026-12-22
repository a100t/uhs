module FiletimeProbe where

import Platform.Filetime
import qualified Data.Time as T
import System.Directory (removeFile)
import System.IO (writeFile)
import Control.Exception (finally)

main = do
  let t = T.UTCTime (T.ModifiedJulianDay 59000) (T.picosecondsToDiffTime 86399999999999999)
      end = T.UTCTime (T.ModifiedJulianDay 59001) (T.secondsToDiffTime 0)
  print (fileTimeToPicoseconds t)
  putStrLn (showTimeDiff end t)
  putStrLn (showTimeDiff t end)
  let path = "uhs-filetime-probe.tmp"
  writeFile path "ok"
  finally (do { setFileTime path end; actual <- getFileTime path; print (actual == end) }) (removeFile path)
  missing <- getFileTime path
  print (missing == fileTime0)
