module CallStack where

import GHC.Stack (HasCallStack,callStack,prettyCallStack)
import Data.List (isPrefixOf)

inner :: HasCallStack => Int -> String
inner n = prettyCallStack callStack

outer :: HasCallStack => Int -> String
outer n = inner (n+1)

contains text [] = False
contains text xs@(_:rest) = isPrefixOf text xs || contains text rest

main = do
  let stack = outer 17
  print (contains "outer" stack)
  print (contains "inner" stack)
  print (contains "outer" (inner 9))
