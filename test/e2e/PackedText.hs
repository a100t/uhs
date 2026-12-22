module PackedText where

import Data.Monoid (mappend, mconcat, mempty)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified System.IO as IO

join :: T.Text -> T.Text -> T.Text
join a b = a <> b

main = do
  let sample = T.pack "A\0\x03bb\x1f680"
  print (T.length sample)
  print (map fromEnum (T.unpack (T.reverse sample)))
  print (T.pack "a" < T.pack "z")
  print (T.null (mempty :: T.Text))
  print (T.concat [sample,T.empty,sample] == join sample sample)
  T.hPutStrLn IO.stdout (T.toLower (T.pack "KOKA") `mappend` T.pack ".kk")
  T.putStrLn (T.intercalate (T.pack ":") [T.pack "a",T.pack "b",T.pack "c"])
  print (T.length (mconcat (map (\n -> sample) [1..5000])))
  print (mconcat [[1,2],[3]] :: [Int])
  putStrLn ("left" <> mempty <> "right")
