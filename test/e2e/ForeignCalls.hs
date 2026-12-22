{-# LANGUAGE ForeignFunctionInterface #-}
module ForeignCalls where

import Foreign.C.String (CString, peekCString, newCString)

data Color = Red | Green | Blue deriving Enum
data Other = A | B deriving Enum

foreign import ccall unsafe "test_set" set :: Int -> IO ()
foreign import ccall "test_get" get :: IO Int
foreign import ccall "test_name" name :: IO CString
foreign import ccall "test_measure" measure :: CString -> Double -> IO Double

putEnum :: Enum a => a -> IO ()
putEnum c = set (fromEnum c)

main = do
  let later = putEnum Blue
  get >>= print
  later
  saved <- name
  get >>= print
  putEnum B
  get >>= print
  peekCString saved >>= putStrLn
  input <- newCString "abcd"
  measure input 2.5 >>= print
  unicode <- newCString "\x03bb\x1f680"
  decoded <- peekCString unicode
  print (map fromEnum decoded)
  putEnum True
  get >>= print
