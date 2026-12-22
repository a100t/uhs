data Box = Box { item :: Int }
main = print (item (Box { size = 2 }))
