module Modules.Left (module Modules.Model, norm) where

import Modules.Model hiding (hiddenByCaller)

private = 1
norm (Point { x = a, y = b }) = a + b + private
