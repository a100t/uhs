module UniqueProbe where
import Common.Unique
import Control.Monad.Trans (lift)
import Control.Monad.Identity

program :: HasUnique m => m (Int,[Int])
program = do
  a <- unique
  setUnique (a+10)
  b <- uniques 3
  return (a,b)

main = do
  print (runUnique 7 program)
  print (runIdentity (runUniqueT 12 program))
  result <- runUniqueT 4 (do { lift (putStrLn "lifted"); liftUnique program })
  print result
