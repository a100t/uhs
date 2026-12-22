module Fixtures.Abstract (Settings(left,right),defaults,inspect) where

data Settings = Hidden { left :: Int, secret :: String, right :: Int }
defaults = Hidden 1 "preserved" 2
inspect s = (left s,secret s,right s)
