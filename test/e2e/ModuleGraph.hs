{-# LANGUAGE ImportQualifiedPost, NamedFieldPuns #-}
module ModuleGraph where

import Modules.Left (Point(..), norm, scale)
import Modules.Right qualified as R
import qualified Data.Char as C

main = do
  let x = 3
  let p = Point { y = 4, x }
  let q = (scale 2 p) { x = 9 }
  print (norm p)
  print (R.norm q)
  print (case R.Point 42 of R.Point n -> n)
  print (C.ord 'A')
  print (y p)
