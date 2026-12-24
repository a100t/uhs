module StringChunks where

import System.IO
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as E

-- A slice outlives the packed value that supplied it. Keep a suffix of
-- the decoded string across unrelated allocations and a second traversal.
sample :: String
sample = concat (replicate 513 "a\0\x03bb\x1f680\255")

main = do
  let bytes = E.encodeUtf8 (T.pack sample)
  print (T.unpack (E.decodeUtf8 bytes) == sample)
  let view = B.take 2049 (B.drop 253 bytes)
      codes = B.unpack view
  print (B.length view,length codes,B.pack codes == view)
  print (length (show view))
  withBinaryFile "chunks.bin" WriteMode (\h -> do
    hPutStr h (replicate 255 'a')
    hPutStr h "\255\0"
    B.hPutStr h view)
  strict <- withBinaryFile "chunks.bin" ReadMode hGetContents'
  h <- openBinaryFile "chunks.bin" ReadMode
  lazy <- hGetContents h
  print (map fromEnum (take 4 (drop 254 lazy)))
  hIsClosed h >>= print
  let tailPart = drop 1023 lazy
  print (length (reverse strict),length tailPart)
  print (strict == lazy,tailPart == drop 1023 strict)
  hIsClosed h >>= print
