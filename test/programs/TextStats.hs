module TextStats where

isSpace c = c == ' ' || c == '\t' || c == '\n'

dropWhile p xs = case xs of
  [] -> []
  x:rest -> if p x then dropWhile p rest else x:rest

break p xs = case xs of
  [] -> ([], [])
  x:rest -> if p x then ([], x:rest) else
    case break p rest of
      (before, after) -> (x:before, after)

words text = case dropWhile isSpace text of
  [] -> []
  rest -> case break isSpace rest of
    (word, remaining) -> word : words remaining

lines text = case text of
  [] -> []
  _ -> case break (== '\n') text of
    (line, []) -> [line]
    (line, _:rest) -> line : lines rest

countWhere p xs = case xs of
  [] -> 0
  x:rest -> (if p x then 1 else 0) + countWhere p rest

isVowel c = c == 'a' || c == 'e' || c == 'i' || c == 'o' || c == 'u'
  || c == 'A' || c == 'E' || c == 'I' || c == 'O' || c == 'U'

longestWord words = case words of
  [] -> ""
  first:rest -> choose first rest
  where
    choose best remaining = case remaining of
      [] -> best
      word:more -> choose (if length word > length best then word else best) more

text = "Haskell makes it easy to describe data.\nLazy lists are useful for streams.\n"

main = do
  putStrLn ("Characters: " ++ show (length text))
  putStrLn ("Lines: " ++ show (length (lines text)))
  putStrLn ("Words: " ++ show (length (words text)))
  putStrLn ("Vowels: " ++ show (countWhere isVowel text))
  putStrLn ("Spaces: " ++ show (countWhere (== ' ') text))
  putStrLn ("Longest word: " ++ longestWord (words text))
