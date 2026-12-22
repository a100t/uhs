module StrictSubtract where

cancel x = x - x
main = print (cancel (error "strict subtraction"))
