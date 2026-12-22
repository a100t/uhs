module Modules.Problem (Problem(..), inspect) where

import Control.Exception
import Data.Typeable

data Problem = Problem Int String deriving (Show, Typeable)

instance Exception Problem where
  displayException (Problem i s) = s ++ ":" ++ show i

inspect :: Typeable a => a -> TypeRep
inspect x = typeOf x
