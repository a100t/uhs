module Directories where

import System.Directory
import System.IO
import System.IO.Error (catchIOError, isDoesNotExistError)
import Data.Time

main = do
  let dir = "test space/inner"
      file = dir ++ "/message"
  createDirectoryIfMissing True dir
  createDirectoryIfMissing False dir
  writeFile file "12345"
  original <- getCurrentDirectory
  setCurrentDirectory dir
  doesFileExist "message" >>= print
  catchIOError (setCurrentDirectory "missing") (print . isDoesNotExistError)
  setCurrentDirectory original
  doesFileExist file >>= print
  doesFileExist dir >>= print
  doesDirectoryExist file >>= print
  doesDirectoryExist dir >>= print
  getFileSize file >>= print
  a <- canonicalizePath file
  b <- canonicalizePath "./test space/inner/../inner/message"
  print (a == b)
  getCurrentDirectory >>= doesDirectoryExist >>= print
  getDirectoryContents dir >>= print . elem "message"
  listDirectory dir >>= print
  let t = UTCTime (ModifiedJulianDay 55000) (secondsToDiffTime 12345)
  setModificationTime file t
  actual <- getModificationTime file
  print (t == actual)
  let copy = dir ++ "/copy"
  copyFileWithMetadata file copy
  copied <- getModificationTime copy
  print (copied == actual)
  readFile copy >>= putStrLn
  removeFile copy
  now <- getCurrentTime
  print (utctDay now /= utctDay t)
  removeFile file
  catchIOError (removeFile file) (print . isDoesNotExistError)
  removeDirectory dir
  removeDirectory "test space"
