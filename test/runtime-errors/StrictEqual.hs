module StrictEqual where

same x = x == x
main = print (same (error "strict equality" :: Int))
