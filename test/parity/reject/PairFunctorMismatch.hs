module PairFunctorMismatch where
bad :: (Bool,Char)
bad = fmap snd ("wrong",(1,'c'))
main = print bad
