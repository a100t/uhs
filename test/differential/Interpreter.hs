module Interpreter where

data Expr
  = Number Int
  | Variable Char
  | Add Expr Expr
  | Sub Expr Expr
  | Mul Expr Expr
  | Div Expr Expr
  | Neg Expr

data ParseResult = ParseError | Parsed Expr String

data EnvEntry = EnvEntry Char Int

skipSpaces s = case s of
  c:rest -> if c == ' ' || c == '\t' || c == '\n' then skipSpaces rest else s
  [] -> []

isDigit c = c >= '0' && c <= '9'
isLetter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

parseNumber s = case s of
  c:_ | isDigit c -> readDigits s 0
  _ -> ParseError

readDigits s acc = case s of
  c:rest | isDigit c -> readDigits rest (acc * 10 + fromEnum c - fromEnum '0')
  _ -> Parsed (Number acc) s

parseExpr s = case parseTerm s of
  ParseError -> ParseError
  Parsed expr rest -> parseExprRest expr rest

parseExprRest left s = case skipSpaces s of
  '+':rest -> continueBinary Add left rest
  '-':rest -> continueBinary Sub left rest
  trimmed -> Parsed left trimmed

continueBinary make left rest = case parseTerm rest of
  ParseError -> ParseError
  Parsed right remaining -> parseExprRest (make left right) remaining

parseTerm s = case parseFactor s of
  ParseError -> ParseError
  Parsed expr rest -> parseTermRest expr rest

parseTermRest left s = case skipSpaces s of
  '*':rest -> continueTerm Mul left rest
  '/':rest -> continueTerm Div left rest
  trimmed -> Parsed left trimmed

continueTerm make left rest = case parseFactor rest of
  ParseError -> ParseError
  Parsed right remaining -> parseTermRest (make left right) remaining

parseFactor s = case skipSpaces s of
  '-':rest -> case parseFactor rest of
    ParseError -> ParseError
    Parsed expr remaining -> Parsed (Neg expr) remaining
  '(':rest -> case parseExpr rest of
    ParseError -> ParseError
    Parsed expr remaining -> case skipSpaces remaining of
      ')':final -> Parsed expr final
      _ -> ParseError
  c:rest | isLetter c -> Parsed (Variable c) rest
  trimmed -> parseNumber trimmed

lookupEnv name env = case env of
  [] -> 0
  EnvEntry key value:rest -> if name == key then value else lookupEnv name rest

eval env expr = case expr of
  Number n -> n
  Variable name -> lookupEnv name env
  Add a b -> eval env a + eval env b
  Sub a b -> eval env a - eval env b
  Mul a b -> eval env a * eval env b
  Div a b -> eval env a `div` eval env b
  Neg a -> negate (eval env a)

evalSource env source = case parseExpr source of
  ParseError -> -999999
  Parsed expr rest -> case skipSpaces rest of
    [] -> eval env expr
    _ -> -999999

env = [EnvEntry 'x' 10, EnvEntry 'y' 3, EnvEntry 'z' 7]

main = do
  print (evalSource env "1+2*3")
  print (evalSource env "(1+2)*3")
  print (evalSource env "20-5-3")
  print (evalSource env "100/5/2")
  print (evalSource env "-x + 20")
  print (evalSource env "x + 2*y")
  print (evalSource env "((x-4)*(y+5))/2")
  print (evalSource env "z * (x - y) + 11")
  print (evalSource env "  12 * ( 3 + unknown )  ")
  print (evalSource env "1+")
  print (evalSource env "(1+2")
  print (evalSource env "1 2")
