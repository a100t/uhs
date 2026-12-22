module Modules.Right (norm, Thing(..)) where

import qualified Modules.Model as M

data Thing = Point Int
private = 2
norm :: M.Point -> Int
norm p = M.x p * M.y p + private
