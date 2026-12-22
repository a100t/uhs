{-# LANGUAGE NamedFieldPuns, RecordWildCards #-}
module Records where

data Entry a = Empty | Entry { key :: Int, value :: a }
data RGB = RGB { red, green, blue :: Int }

unpack Entry{key, value} = key + value
colour RGB{..} = red + green + blue
create red green blue = RGB{..}
change r = r { value = "new" }

main = do
  let original = Entry { value = 11, key = 7 }
  print (unpack original)
  putStrLn (value (change original))
  print (colour ((create 1 2 3) { blue = 30 }))
  print (key (Entry { key = 9, value = error "lazy field" }))
  print (case original of Entry { value = x } -> x)
