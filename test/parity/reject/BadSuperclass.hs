module BadSuperclass where
class RealFloat a => Parse a where
  parse :: String -> Maybe a
instance Parse Int where
  parse _ = Nothing
main = return ()
