{-# LANGUAGE BangPatterns #-}
module StrictPattern where

must !x = 1
main = print (must (error "strict argument"))
