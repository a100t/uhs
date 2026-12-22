module Modules.Model (Point(..), scale, hiddenByCaller) where

data Point = Point { x, y :: Int }

scale k p = Point { y = k * y p, x = k * x p }
hiddenByCaller = 98
private = 7
