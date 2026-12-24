module Main where

import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as E

-- Estimate how much space is needed to escape overlapping pieces of a
-- UTF-8 log. Windows can start or end inside a multibyte character.
escaped :: B.ByteString -> Int
escaped bytes = sum (map cost (B.unpack bytes))
  where
    cost b | b < 32 || b > 126 = 3
           | b == 37 = 3
           | otherwise = 1

windows :: B.ByteString -> Int -> Int -> Int
windows bytes 0 total = total
windows bytes n total =
  let offset = (n*157) `mod` B.length bytes
      part = B.take (300 + n `mod` 801) (B.drop offset bytes)
      next = total + escaped part
  in next `seq` windows bytes (n-1) next

main = do
  c <- getChar
  let row = c : "\tstatus=93% \x03bb \x1f680\r\n"
      bytes = E.encodeUtf8 (T.pack (concat (replicate 512 row)))
  print (windows bytes (fromEnum c * 8) 0)
