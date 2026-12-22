module MissingApplicative where
data Box a = Box a
instance Monad Box where
  Box x >>= k = k x
main = pure ()
