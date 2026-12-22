{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module Effects where
import Control.Monad.Reader
import Control.Monad.State.Strict
import Control.Monad.Writer

newtype Step a = Step (ReaderT Int (State Int) a)
  deriving (Functor, Applicative, Monad, MonadReader Int, MonadState Int)

tick :: Step Int
tick = do
  delta <- ask
  modify' (+delta)
  get

program :: Step (Int,Int,Int)
program = do
  x <- tick
  y <- local (+4) tick
  z <- tick
  return (x,y,z)

record :: ReaderT Int (Writer ([Int],String)) (Int,([Int],String))
record = do
  n <- asks (+1)
  tell ([n],"begin")
  pair <- censor (const mempty) (listen (do { tell ([n+1],"inner"); return n }))
  lift (tell ([],"end"))
  return pair

main = do
  let Step action = program
  print (runState (runReaderT action 2) 10)
  print (runWriter (runReaderT record 6))
  print (runReader (local (+2) (asks (*3))) (4::Int))
