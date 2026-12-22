module WrongKind where
data Wrap m a = Wrap (m a)
bad :: Wrap Int Bool
bad = undefined
main = return ()
