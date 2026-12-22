module PatternGuards where

select :: Int -> Maybe (Int,Int) -> Int
select x p | Just (x,y) <- p, x > 0, Just z <- halve y = x + z
           | x > 0 = x
  where halve n = if evenN n then Just (div n 2) else Nothing
        evenN n = mod n 2 == 0
select _ _ = -1

choose :: Maybe Int -> Int
choose m = case m of
  Just n | n > 0, Just k <- Just (n+1) -> k
  _ -> 0

main = do
  print (map (select 5) [Nothing,Just (2,8),Just (-1,undefined),Just (7,1)])
  print (select 0 Nothing)
  print (map choose [Nothing,Just 3,Just 0])
