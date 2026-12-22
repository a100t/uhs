module ActionMethods where

import Control.Applicative
import Control.Monad
import Modules.Outcome

observe :: Outcome Int Int -> IO ()
observe (Good x p) = print (x, maybe 0 id p)
observe (Bad msgs p) = print (length msgs,maybe 0 id p)

work :: Outcome Int Int
work = do
  x <- Good 40 (Just 3)
  pure ()
  return (x+2)

main = do
  print (case Just (undefined :: Int) of { Just{} -> True; Nothing{} -> False })
  observe work
  observe ((+) <$> work <*> pure 10)
  observe (Bad ["a"] (Just 1) <|> Bad ["b"] Nothing)
  observe (empty <|> (work `mplus` undefined))
  observe (do { Just x <- pure Nothing; pure x })
  observe (fail "stop" >> undefined)
  print (maybe 0 id (do { Just x <- Just Nothing; return (x :: Int) }))
  print (either length id (fmap (+1) (Right 8 :: Either String Int)))
  print (do { x <- [1,2]; y <- [3,4]; pure (x*y :: Int) })
  print ((+) <$> [1,2] <*> [3,4 :: Int])
  result <- pure (+1) <*> return (6 :: Int)
  print result
