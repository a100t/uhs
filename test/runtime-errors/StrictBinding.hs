{-# LANGUAGE BangPatterns #-}
module StrictBinding where

main = print (let !n = error "strict binding" in 3)
