module Timesheet where

-- Times use the local 24-hour clock. Shifts may end after midnight.
data Clock = Clock Int Int
data Shift = Shift String Clock Clock Int

minutes (Clock h m) = h * 60 + m

paid (Shift _ start end unpaid) = elapsed - unpaid
  where
    delta = minutes end - minutes start
    elapsed = if delta < 0 then delta + 24 * 60 else delta

duration n = show (n `div` 60) ++ "h " ++ show (n `mod` 60) ++ "m"

report [] total = putStrLn ("Paid time: " ++ duration total)
report (s@(Shift day _ _ _):rest) total = do
  let worked = paid s
  putStrLn (day ++ ": " ++ duration worked)
  report rest (total + worked)

week =
  [ Shift "Mon" (Clock 9 0) (Clock 17 30) 30
  , Shift "Tue" (Clock 8 45) (Clock 13 15) 15
  , Shift "Thu" (Clock 21 30) (Clock 5 0) 30
  ]

main :: IO ()
main = report week 0
