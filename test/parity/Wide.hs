module Wide where

data Wide = Wide Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int
                 Int Int Int Int Int Int Int Int Int Int Int Int Int Int Int !Int

start = Wide 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16
finish f = f 17 18 19 20 21 22 23 24 25 26 27 28 29 30 31 (length [1..300])
extract (Wide x _ _ _ _ _ _ _ _ _ _ _ _ _ _ y _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ z) = x+y+z
main = print (extract (finish start))
