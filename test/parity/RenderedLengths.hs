module RenderedLengths where

import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as E
import Control.Exception

data Problem = Problem Int deriving Show
instance Exception Problem

data Hidden = Hidden Int
instance Show Hidden where
  show _ = "redacted"

width :: Int -> Int
width x = length (show x)

shared :: Int -> Int
shared n = let s = show (n-1)
               a = length s
           in a + length s

mixed :: Int -> (Int,String,Int)
mixed n = let s = show n in (length s,s,length (reverse s))

main = do
  let edges = [minBound,minBound+1,-2305843009213693953,-10,-1,0,9,10,
               2305843009213693951,2305843009213693952,maxBound] :: [Int]
  print (map mixed edges)
  print (map width edges,map shared edges)
  print (length (filter (/= '-') (concatMap show edges)))
  print (length (show (10^70 :: Integer)),length (show (-0.5 :: Double)))
  print (length (show "a\x1f680\n"),length (show True))
  let t = T.pack (concat (replicate 500 "a\0\x03bb\x1f680"))
      bs = B.drop 257 (E.encodeUtf8 t)
      xs = B.unpack bs
  print (length (T.unpack t),length (B.unpack bs),length xs + length xs)
  -- A Char range can cross into surrogate code points. Packed text must
  -- use replacement characters before computing or reusing its length.
  let boundary = T.pack (take 3 ['\xd7ff'..'\xe000'])
  print (length (T.unpack boundary),map fromEnum (T.unpack boundary))
  let bad = throw (Problem 77) :: Int
  print (length (show (Hidden bad)),const 5 (width bad) :: Int)
  catch (evaluate (shared bad) >>= print) (\(Problem n) -> print n)
