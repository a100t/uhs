module Text.Parsec.Error where
import Text.Parsec.Pos
import Data.List (intercalate,nub)

data Message = SysUnExpect String | UnExpect String | Expect String | Message String
data ParseError = ParseError !SourcePos [Message]
errorPos (ParseError pos _) = pos
errorMessages (ParseError _ ms) = ms
messageString (SysUnExpect s) = s
messageString (UnExpect s) = s
messageString (Expect s) = s
messageString (Message s) = s
newErrorUnknown p = ParseError p []
newErrorMessage m p = ParseError p [m]
addErrorMessage m (ParseError p ms) = ParseError p (m:ms)
setErrorPos p (ParseError _ ms) = ParseError p ms
mergeError a@(ParseError p xs) b@(ParseError q ys)
  | null xs = b
  | null ys = a
  | p > q = a
  | p < q = b
  | otherwise = ParseError p (xs ++ ys)

replaceExpected label (ParseError p ms) = ParseError p (Expect label : filter other ms)
  where other (Expect _) = False
        other _ = True

instance Show ParseError where
  show (ParseError pos ms) = show pos ++ ":\n" ++ describe ms

describe [] = "unknown parse error"
describe ms = intercalate "\n" (unexpected ++ expected ++ reasons)
  where
    found = [s | SysUnExpect s <- ms]
    explicit = [s | UnExpect s <- ms]
    unexpected = case explicit ++ found of
      [] -> []
      s:_ -> ["unexpected " ++ (if null s then "end of input" else s)]
    expected = case nub [s | Expect s <- ms, not (null s)] of
      [] -> []
      [s] -> ["expecting " ++ s]
      xs -> ["expecting " ++ intercalate ", " (init xs) ++ " or " ++ last xs]
    reasons = nub [s | Message s <- ms, not (null s)]
