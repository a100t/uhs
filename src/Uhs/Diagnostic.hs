-- Rust-style rendering for the phase errors produced by the existing passes.
-- The passes keep their small Either String interface; this module recognizes
-- their optional leading source span and adds the source excerpt centrally.

module Uhs.Diagnostic (renderDiagnostic) where

import Uhs.SrcLoc

renderDiagnostic :: String -> String -> String -> String
renderDiagnostic filename source err =
  let (phase, rest) = splitPhase err
      (location, detail) = splitLocation rest
      (message, help) = case breakOn "\nhelp: " detail of
        Just pair -> pair
        Nothing -> (detail, helpFor detail)
      code = errorCode phase message
      title = diagnosticTitle message
      heading = "error[" ++ code ++ "]: " ++ title ++ "\n"
  in heading ++ case location of
    Nothing -> "  --> " ++ filename ++ "\n" ++ notes message help
    Just sp -> renderSpan filename source sp ++ notes message help

splitPhase :: String -> (String, String)
splitPhase err = case breakOn ": " err of
  Just (phase, rest) | isPhase phase -> (phase, rest)
  _ -> ("C", err)

isPhase :: String -> Bool
isPhase phase = phase `elem`
  [ "LEX ERROR", "PARSE ERROR", "FIXITY ERROR", "RENAME ERROR"
  , "TYPE ERROR", "CORE ERROR", "CODEGEN ERROR", "C ERROR", "MODULE ERROR" ]

errorCode :: String -> String -> String
errorCode phase message
  | contains "unbound name" message = "E0433"
  | contains "occurs check" message = "E0309"
  | contains "duplicate" message = "E0428"
  | contains "no top-level main" message = "E0601"
  | otherwise = case phase of
      "LEX ERROR" -> "E0001"
      "PARSE ERROR" -> "E0002"
      "FIXITY ERROR" -> "E0003"
      "RENAME ERROR" -> "E0004"
      "TYPE ERROR" -> "E0308"
      "CORE ERROR" -> "E0005"
      "CODEGEN ERROR" -> "E0006"
      "MODULE ERROR" -> "E0432"
      _ -> "E0007"

diagnosticTitle :: String -> String
diagnosticTitle message
  | contains "cyclic import" message = "cyclic import"
  | contains "cannot find module" message = "module not found"
  | contains "does not export" message = "unknown import"
  | contains "ambiguous import" message = "ambiguous import"
  | contains "record field" message = "invalid record field"
  | contains "type mismatch" message = "type mismatch"
  | contains "occurs check" message = "infinite type"
  | contains "unbound name" message = "unbound name"
  | contains "unbound type variable" message = "unbound type variable"
  | contains "unknown type constructor" message = "unknown type constructor"
  | contains "no top-level main" message = "missing `main`"
  | contains "duplicate" message = "duplicate definition"
  | contains "unterminated string" message = "unterminated string literal"
  | contains "unterminated char" message = "unterminated character literal"
  | contains "unexpected character" message = "unexpected character"
  | contains "delimiter" message = message
  | contains "non-associative operator" message = "ambiguous operator chain"
  | contains "outside the 64-bit Int range" message = "integer literal out of range"
  | contains "expected an expression" message = "missing expression"
  | contains "expected '" message = "unexpected syntax"
  | contains "unexpected token" message = "unexpected syntax"
  | contains "no alternative" message = "unexpected syntax"
  | otherwise = "compilation failed"

splitLocation :: String -> (Maybe Span, String)
splitLocation text = case parsePos text of
  Nothing -> (Nothing, text)
  Just (start, '-':rest) -> case parsePos rest of
    Just (end, suffix) -> case stripPrefix ": " suffix of
      Just message -> (Just (Span start end), message)
      Nothing -> (Nothing, text)
    Nothing -> (Nothing, text)
  Just (start, suffix) -> case stripPrefix ": " suffix of
    Just message -> (Just (Span start start), message)
    Nothing -> (Nothing, text)

parsePos :: String -> Maybe (Pos, String)
parsePos text = case decimal text of
  Nothing -> Nothing
  Just (line, ':':rest) -> case decimal rest of
    Just (col, suffix) -> Just (Pos line col, suffix)
    _ -> Nothing
  _ -> Nothing

decimal :: String -> Maybe (Int, String)
decimal text = case spanDigits text of
  ([], _) -> Nothing
  (digits, rest) -> Just (readDecimal digits 0, rest)

spanDigits :: String -> (String, String)
spanDigits [] = ([], [])
spanDigits (c:rest)
  | c >= '0' && c <= '9' = case spanDigits rest of
      (digits, suffix) -> (c:digits, suffix)
  | otherwise = ([], c:rest)

readDecimal :: String -> Int -> Int
readDecimal [] acc = acc
readDecimal (c:rest) acc = readDecimal rest (acc * 10 + fromEnum c - fromEnum '0')

renderSpan :: String -> String -> Span -> String
renderSpan filename source (Span start end) =
  let line = posLine start
      col = posCol start
      lineText = sourceLine line source
      number = show line
      width = length number
      gutter = replicate (width + 1) ' ' ++ "|"
      caretCount = if posLine end == line
        then max 1 (posCol end - col)
        else 1
      available = max 1 (length lineText - col + 1)
      carets = replicate (min caretCount available) '^'
  in "  --> " ++ filename ++ ":" ++ number ++ ":" ++ show col ++ "\n"
    ++ gutter ++ "\n"
    ++ " " ++ number ++ " | " ++ lineText ++ "\n"
    ++ gutter ++ " " ++ replicate (max 0 (col - 1)) ' ' ++ carets ++ "\n"
    ++ gutter ++ "\n"

sourceLine :: Int -> String -> String
sourceLine target source = go 1 (lines source)
  where
    go _ [] = ""
    go n (line:rest)
      | n == target = line
      | otherwise = go (n + 1) rest

notes :: String -> String -> String
notes message hint = (if message == diagnosticTitle message then "" else "   = note: " ++ message ++ "\n") ++ case hint of
  "" -> ""
  help -> "   = help: " ++ help ++ "\n"

helpFor :: String -> String
helpFor message
  | contains "unbound name" message =
      "check the spelling, or add a binding before this use"
  | contains "no top-level main" message =
      "add an entry point, for example: main = putStrLn \"Hello\""
  | contains "type mismatch" message =
      "make the expression and its context have the same type"
  | contains "occurs check" message =
      "a value cannot have a type that contains itself"
  | contains "no alternative" message =
      "check for a missing operand, operator, delimiter, or declaration body"
  | contains "unterminated string" message =
      "close the literal with a double quote, or use a string gap for a multi-line literal"
  | contains "unterminated char" message =
      "a character literal needs a closing single quote"
  | contains "outside the 64-bit Int range" message =
      "use a literal between -9223372036854775808 and 9223372036854775807"
  | contains "not supported" message =
      "remove this unsupported construct or rewrite it using supported declarations"
  | otherwise = ""

breakOn :: String -> String -> Maybe (String, String)
breakOn needle haystack = search [] haystack
  where
    search _ [] = Nothing
    search before rest@(c:cs)
      | needle `prefixOf` rest = Just (reverse before, drop (length needle) rest)
      | otherwise = search (c:before) cs

stripPrefix :: String -> String -> Maybe String
stripPrefix prefix text
  | prefix `prefixOf` text = Just (drop (length prefix) text)
  | otherwise = Nothing

prefixOf :: String -> String -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys

contains :: String -> String -> Bool
contains needle haystack = case breakOn needle haystack of
  Just _ -> True
  Nothing -> False
