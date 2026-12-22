module Builder where

import Data.Text.Encoding (encodeUtf8)
import qualified Data.ByteString as Bytes
import qualified Data.Text.Lazy.Builder as B
import qualified Data.Text.Lazy as TL
import System.IO (stdout)

chunk :: B.Builder
chunk = B.singleton '\x03bb' <> B.fromString "\0\x1f680"

main = do
  let dataBytes = encodeUtf8 (TL.toStrict (B.toLazyText chunk))
  print (Bytes.length dataBytes)
  print (Bytes.unpack dataBytes)
  print (Bytes.pack (Bytes.unpack dataBytes) == dataBytes)
  print (Bytes.unpack (Bytes.pack [0,255] <> Bytes.pack [1,2]))
  let chunks = mconcat (map (\n -> chunk) [1..4000])
  print (Bytes.length (encodeUtf8 (TL.toStrict (B.toLazyText chunks))))
  Bytes.hPutStr stdout (encodeUtf8 (TL.toStrict (B.toLazyText (B.fromString "done\n"))))
