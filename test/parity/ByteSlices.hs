module ByteSlices where
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import System.IO

main = do
  let bs = T.encodeUtf8 (T.pack "a\0\955\128512")
  print (T.length (T.decodeUtf8 bs),B.length bs)
  print (T.unpack (T.decodeUtf8 (B.drop 2 bs)))
  print (B.unpack (B.take (-1) bs), B.null (B.drop 99 bs))
  print (C.unpack (C.snoc (C.pack "ab") '\511'))
  let (prefix,suffix) = C.span (/=':') (C.pack "abc:xyz")
  print (C.unpack prefix,C.unpack suffix)
  print (C.all (/=':') prefix,C.foldl (\n _ -> n+1) (0::Int) suffix)
  withBinaryFile "bytes" WriteMode (\h -> B.hPutStr h bs)
  stored <- B.readFile "bytes"
  print (stored == bs)
  let mid = B.take 6 (B.drop 2 (B.append stored stored))
  print (B.index mid 2,B.head mid,B.length (B.init mid))
  print (B.concat [B.take 4 mid,B.drop 4 mid] == mid)
  print (T.encodeUtf8 (T.decodeUtf8 mid) == mid)
  withBinaryFile "slice" WriteMode (\h -> B.hPutStr h mid)
  print (C.head (C.tail (C.pack "abc")))
