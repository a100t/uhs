module ExpenseReport where

data Category = Food | Travel | Housing | Other deriving (Eq)
data Expense = Expense Category Int String

categoryName category = case category of
  Food -> "Food"
  Travel -> "Travel"
  Housing -> "Housing"
  Other -> "Other"

amount (Expense _ value _) = value
description (Expense _ _ text) = text
category (Expense kind _ _) = kind

totalFor wanted expenses = case expenses of
  [] -> 0
  expense:rest -> (if category expense == wanted then amount expense else 0)
    + totalFor wanted rest

grandTotal expenses = case expenses of
  [] -> 0
  expense:rest -> amount expense + grandTotal rest

largest expenses = case expenses of
  [] -> Expense Other 0 "none"
  first:rest -> choose first rest
  where
    choose best remaining = case remaining of
      [] -> best
      expense:more -> choose
        (if amount expense > amount best then expense else best) more

countCategory wanted expenses = case expenses of
  [] -> 0
  expense:rest -> (if category expense == wanted then 1 else 0)
    + countCategory wanted rest

expenses =
  [ Expense Food 42 "Groceries"
  , Expense Travel 18 "Metro pass"
  , Expense Housing 950 "Rent"
  , Expense Food 17 "Coffee and lunch"
  , Expense Other 12 "Notebook"
  , Expense Travel 85 "Train ticket"
  ]

main = do
  putStrLn "Monthly expense report"
  putStrLn ("Food: " ++ show (totalFor Food expenses))
  putStrLn ("Travel: " ++ show (totalFor Travel expenses))
  putStrLn ("Housing: " ++ show (totalFor Housing expenses))
  putStrLn ("Other: " ++ show (totalFor Other expenses))
  putStrLn ("Total: " ++ show (grandTotal expenses))
  putStrLn ("Largest: " ++ description (largest expenses))
  putStrLn ("Food purchases: " ++ show (countCategory Food expenses))
