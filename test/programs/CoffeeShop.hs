module CoffeeShop where

-- The till accepts one item per line and closes the order on "done".
data Item = Item String Int

menu = [Item "tea" 205, Item "espresso" 300, Item "scone" 175]

price cents = "$" ++ show (cents `div` 100) ++ "." ++ digits
  where
    change = cents `mod` 100
    digits = if change < 10 then "0" ++ show change else show change

addItem :: String -> [Item] -> Int -> IO ()
addItem name [] total = do
  putStrLn ("Unknown item: " ++ name)
  checkout total
addItem name (Item label cents : rest) total
  | name == label = do
      putStrLn (name ++ " " ++ price cents)
      checkout (total + cents)
  | otherwise = addItem name rest total

checkout :: Int -> IO ()
checkout total = do
  name <- getLine
  if name == "done" then putStrLn ("Total " ++ price total)
    else addItem name menu total

main :: IO ()
main = checkout 0
