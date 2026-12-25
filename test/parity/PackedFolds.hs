module PackedFolds where

import Control.Exception
import qualified Data.ByteString as B
import qualified Data.List as L
import qualified Data.Text as T
import qualified Data.Text.Encoding as E

data Problem = Problem Int deriving Show
instance Exception Problem

observe :: Int -> IO ()
observe x = catch (evaluate x >>= print) (\(Problem n) -> print n)

-- Force the result of each step, but allow either argument to be ignored.
walk _ z [] = z
walk f a (x:xs) = let b = f a x in b `seq` walk f b xs

mix :: Int -> Int -> Int
mix a b = a * 257 - b

score :: Int -> Char -> Int
score salt c = (fromEnum c + salt) * 17

totals :: B.ByteString -> IO ()
totals bs = do
  print (sum (map wide (B.unpack bs)),length (filter outside (B.unpack bs)))
  print (product (map wide (B.unpack bs)))
  print (sum (map (\b -> if b == 0 then B.length bs else fromEnum b) (B.unpack bs)))
  where
    wide b | b > 127 = 9223372036854775807 :: Int
           | otherwise = -2305843009213693953
    outside b = b < 32 || b > 126

-- A strict loop can carry lazy fields, or consume none of the mapped items.
strict text short bytes = do
  print (walk mix 99 (map (score 3) (T.unpack text)))
  print (walk (\a c -> fromEnum c:a) [] (filter (> '\x7f') (T.unpack short)))
  print (L.foldl' (\a b -> a - fromEnum b) 0 (filter (<128) (B.unpack bytes)))
  print (walk (\a c -> c:a) [] (T.unpack short) == reverse (T.unpack short))

lazy text bytes bad = do
  observe (walk undefined 23 (filter (const False) (T.unpack text)))
  observe (walk (\_ x -> x) bad (map fromEnum (B.unpack bytes)))
  observe (walk (\n _ -> n+1) 0 (map (const bad) (T.unpack text)))
  observe (L.foldl' (\n _ -> n+1) 0 (map (const bad) (B.unpack bytes)))

main = do
  let row = "\0\x7f\x80\x7ff\x800\xd7ff\xe000\xffff\x10000\x10ffff"
      raw = E.encodeUtf8 (T.pack (concat (replicate 91 row)))
      bytes = B.take 1025 (B.drop 5 raw)
      text = E.decodeUtf8 (B.drop 2 raw)
      short = T.pack row
      bad = throw (Problem 42) :: Int
  print (sum (map fromEnum (B.unpack bytes)),length (filter (>127) (B.unpack bytes)))
  print (foldr (+) 31 (map (score 17) (T.unpack text)),length (filter (/= '\0') (T.unpack text)))
  print (product (map (\c -> fromEnum c + 3) (T.unpack short)) :: Int)
  print (foldr (*) (-7) (map (\b -> 2 * fromEnum b + 1) (B.unpack bytes)) :: Int)
  print (L.foldl' mix 7 (map fromEnum (B.unpack bytes)))
  print (L.foldl' (\a c -> mix a (fromEnum c)) 12 (T.unpack text))
  totals bytes
  totals B.empty
  strict text short bytes
  lazy text bytes bad
  -- Empty inputs, rejected items and discarded mapped values are lazy.
  observe (foldr (+) 19 (map undefined (B.unpack B.empty)))
  observe (foldr (+) 1 (map (\c -> if c == '\0' then bad else fromEnum c) (T.unpack short)))
  observe (foldr (*) 1 (map (\c -> if c == '\x80' then bad else 0) (T.unpack short)))
  observe (foldr (*) bad (map fromEnum (B.unpack B.empty)))
  observe (sum (map fromEnum (T.unpack (throw (Problem 73)))))
  -- Lazy right folds, non-Int arithmetic and shared lists keep their order.
  observe (foldr const bad (map fromEnum (B.unpack bytes)))
  print (foldr (-) 4 (map fromEnum (T.unpack short)))
  print (sum (map (\c -> toInteger (fromEnum c) * 10^25) (T.unpack short)) :: Integer)
  print (foldr (+) 0.5 (map (\c -> if c == '\0' then 1.25 else 0.25) (T.unpack short)) :: Double)
  let xs = T.unpack short
  print (sum (map fromEnum xs),map fromEnum (reverse xs))
