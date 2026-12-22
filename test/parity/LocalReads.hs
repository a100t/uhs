module LocalReads where

results :: (Int,Integer,Int)
results = (option 0 id (Just "4"),option 6 id Nothing,option 7 id (Just "8!"))
  where
    option def f mb = if def == (-1) then f (-1) else parse def f mb
    parse def f mb = case mb of
      Nothing -> f def
      Just s -> case reads s of
        (i,""):_ -> f i
        _ -> f def

main = print results
