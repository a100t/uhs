-- Lexer torture test.
module Foo.Bar where

import qualified Data.List as DL
import M.Sub ( x, Y(..) )

data Color = Red | Blue | Green deriving (Eq, Show)

-- a comment with symbols -> {- etc
{- nested {- comment -} still comment
   across lines -}

nums :: [Int]
nums = [0x1f, 0o17, 42, 1_000_000, -3]

fl :: [Double]
fl = [1.5, 0.25e-2, 3e10, 1..5]

str = "a\n\t\"\\ \65\o101\x42\&x\ \  gap"
str2 = "line1 \
       \line2"
ch  = 'x'; nl = '\n'; ctl = '\ESC'; num = '\65'

ops = f . g <$> [1..] ++ xs !! i
qops = M.Foo M.+ M.:+

cond x
  | x > 0     = "pos"
  | otherwise = "neg"

main = do
  let f (Just a@(x:xs)) = a
      f _ = []
      g `q` y = q y
  case f nums of
    [] -> print ()
    [_] -> print ()
    xs@(_:_:_) -> do
      print (xs !! 0)
      where _ = 2
