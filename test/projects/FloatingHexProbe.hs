module FloatingHexProbe where

import Data.Numbers.FloatingHex
import Control.Monad (mapM_)
import Language.Haskell.TH.Quote
import Language.Haskell.TH.Syntax

parse :: String -> IO ()
parse s = do
  putStrLn (maybe "invalid" (\x -> showHFloat x "") (readHFloat s :: Maybe Double))
  putStrLn (maybe "invalid" (\x -> showHFloat x "") (readHFloat s :: Maybe Float))

main = do
  putStrLn (showHFloat (212.21 :: Double) "!")
  putStrLn (showHFloat (-12.76 :: Float) "")
  mapM_ parse ["0x1.f44abd5aa7ca4p+25", "-0x0p+0", "+0X1P+2", "-0x1.abcp-2",
               "0x1p-1074", "0x1p-1075", "0x1.fffffffffffffp1023", "0x1p1024",
               "0x1.00000000000008p0", "0x1p-149", "0x1.fffffep127", "NaN", "-Infinity",
               "", "12", "0xz.0p2", "0x1p", "0x1p1junk"]
  runQ (quoteExp hf "0x1.4p1") >>= print
  runQ (quotePat hf "0x1.8p-3") >>= print
