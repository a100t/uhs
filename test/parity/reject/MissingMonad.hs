module MissingMonad where
bad :: Functor m => m Int -> m Int
bad action = action >>= (\x -> action)
main = return ()
