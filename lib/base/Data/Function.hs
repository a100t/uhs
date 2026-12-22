module Data.Function (id,const,(.),flip,($),(&),fix,on) where
import Prelude
infixl 1 &
x & f = f x
fix f = let x = f x in x
infixl 0 `on`
on op f a b = op (f a) (f b)
