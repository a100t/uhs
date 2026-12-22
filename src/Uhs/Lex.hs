-- Lexer: source -> [Token] with layout resolution.
-- Two phases: raw lexing (comments, literals, qualified names merged),
-- then a layout pass inserting virtual '{', '}' and ';'.

module Uhs.Lex where

import Uhs.SrcLoc

data Token
  = TId Span String          -- lowercase identifier
  | TCon Span String         -- uppercase identifier
  | TQId Span String String  -- qualified varid: M.x
  | TQCon Span String String -- qualified conid: M.X
  | TVarSym Span String      -- operator: +, <$>, ...
  | TConSym Span String      -- operator with leading ':'
  | TIntLit Span Int
  | TBigLit Span String
  | TCharLit Span Char
  | TStrLit Span String
  | TFloatLit Span String
  | TKw Span String          -- reserved word
  | TPunc Span Char          -- ( ) [ ] , ; ` { }
  | TArrow Span              -- ->
  | TLArrow Span             -- <-
  | TFatArrow Span           -- =>
  | TColon2 Span             -- ::
  | TDotDot Span             -- ..
  | TVLCurly Span Int        -- virtual { with block indent
  | TVRCurly Span            -- virtual }
  | TVSemi Span              -- virtual ;
  | TEof Span

tokSpan :: Token -> Span
tokSpan t = case t of
  TId s _ -> s
  TCon s _ -> s
  TQId s _ _ -> s
  TQCon s _ _ -> s
  TVarSym s _ -> s
  TConSym s _ -> s
  TIntLit s _ -> s
  TBigLit s _ -> s
  TCharLit s _ -> s
  TStrLit s _ -> s
  TFloatLit s _ -> s
  TKw s _ -> s
  TPunc s _ -> s
  TArrow s -> s
  TLArrow s -> s
  TFatArrow s -> s
  TColon2 s -> s
  TDotDot s -> s
  TVLCurly s _ -> s
  TVRCurly s -> s
  TVSemi s -> s
  TEof s -> s

showToken :: Token -> String
showToken t = case t of
  TId _ s -> "id " ++ s
  TCon _ s -> "con " ++ s
  TQId _ m s -> "qid " ++ m ++ "." ++ s
  TQCon _ m s -> "qcon " ++ m ++ "." ++ s
  TVarSym _ s -> "varsym " ++ s
  TConSym _ s -> "consym " ++ s
  TIntLit _ i -> "int " ++ show i
  TBigLit _ text -> "int " ++ text
  TCharLit _ c -> "char " ++ show c
  TStrLit _ s -> "str " ++ show s
  TFloatLit _ d -> "float " ++ d
  TKw _ s -> "kw " ++ s
  TPunc _ c -> "punc " ++ [c]
  TArrow _ -> "arrow"
  TLArrow _ -> "larrow"
  TFatArrow _ -> "fatarrow"
  TColon2 _ -> "::"
  TDotDot _ -> ".."
  TVLCurly _ i -> "layout{ " ++ show i
  TVRCurly _ -> "layout}"
  TVSemi _ -> "layout;"
  TEof _ -> "eof"

reservedWords :: [String]
reservedWords =
  [ "case", "class", "data", "default", "deriving", "do", "else", "foreign"
  , "if", "import", "in", "infix", "infixl", "infixr", "instance", "let"
  , "module", "newtype", "of", "then", "type", "where" ]

isIdChar :: Char -> Bool
isIdChar c = isAlphaNum c || c == '_' || c == '\''

isAlphaNum :: Char -> Bool
isAlphaNum c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
           || (c >= '0' && c <= '9')

isLowerChar :: Char -> Bool
isLowerChar c = c >= 'a' && c <= 'z'

isUpperChar :: Char -> Bool
isUpperChar c = c >= 'A' && c <= 'Z'

isDigitChar :: Char -> Bool
isDigitChar c = c >= '0' && c <= '9'

isSymChar :: Char -> Bool
isSymChar c = c `elem` "!#$%&*+./<=>?@\\^|~-:"
  || (c >= '\x2190' && c <= '\x22ff') || (c >= '\x2a00' && c <= '\x2aff')

-- | Lex a whole source string to tokens (with layout).
lexSource :: String -> Either String [Token]
lexSource src = case lexRaw (Pos 1 1) src [] of
  Left err -> Left err
  Right toks -> Right (addLayout toks)

-- Intermediate raw token.
data RawTok = RawTok Span RawKind

data RawKind
  = RKId String | RKCon String | RKQId String String
  | RKVarSym String | RKConSym String
  | RKInt Int | RKBig String | RKChar Char | RKStr String | RKFloat String
  | RKW String | RKP Char | RKArrow | RKLArrow | RKFatArrow | RKColon2
  | RKDotDot

advanceN :: Pos -> String -> Pos
advanceN pos = foldl advC pos

-- | Lex raw tokens (no layout). Accumulator is reversed.
lexRaw :: Pos -> String -> [RawTok] -> Either String [RawTok]
lexRaw pos inp acc =
  let (pos1, rest) = stepWs pos inp
  in case rest of
    [] -> Right (reverse acc)
    (c:cs) ->
      if c == '_' || isLowerChar c then lexName pos1 c cs acc
      else if isUpperChar c then lexConName pos1 c cs acc
      else if isDigitChar c then lexNum pos1 c cs acc
      else if c == '"' then lexString pos1 cs acc
      else if c == '\'' then lexCharLit pos1 cs acc
      else if c == '-' then lexMinus pos1 cs acc
      else if c == '{' then
        case cs of
          '-':_ -> lexNestedComment pos1 cs acc
          _ -> simple pos1 "{" (RKP '{') cs acc
      else if isSymChar c then lexSym pos1 c cs acc
      else if c `elem` "()[]}`,;" then simple pos1 [c] (RKP c) cs acc
      else Left (show pos1 ++ ": unexpected character " ++ show c)

-- | Emit a token whose text is exactly s, continue lexing rest.
simple :: Pos -> String -> RawKind -> String -> [RawTok] -> Either String [RawTok]
simple pos s k rest acc =
  lexRaw (advanceN pos s) rest (RawTok (Span pos (advanceN pos s)) k : acc)

stepWs :: Pos -> String -> (Pos, String)
stepWs pos inp = case inp of
  ' ':cs -> stepWs (advC pos ' ') cs
  '\t':cs -> stepWs (tabPos pos) cs
  '\n':cs -> stepWs (nlPos pos) cs
  '\r':cs -> stepWs (advC pos '\r') cs
  '-':'-':rest -> case skipLine (advC (advC pos '-') '-') rest of
    (p2, r) -> stepWs p2 r
  _ -> (pos, inp)

-- | True if "--" starts a comment: char after is not a symbol char.
-- | Any '--' starts a line comment (there is no '--' operator in Haskell).
isLineComment :: String -> Bool
isLineComment _ = True

skipLine :: Pos -> String -> (Pos, String)
skipLine pos inp = case inp of
  [] -> (pos, [])
  '\n':cs -> (nlPos pos, cs)
  c:cs -> skipLine (advC pos c) cs

tabPos :: Pos -> Pos
tabPos (Pos l c) = Pos l (((c `div` 8) + 1) * 8)

nlPos :: Pos -> Pos
nlPos (Pos l _) = Pos (l + 1) 1

advC :: Pos -> Char -> Pos
advC (Pos l _) '\n' = Pos (l + 1) 1
advC (Pos l c) _ = Pos l (c + 1)

-- | Skip nested {- -} comment.
lexNestedComment :: Pos -> String -> [RawTok] -> Either String [RawTok]
lexNestedComment start inp acc = go start 1 inp
  where
    go pos depth s = case s of
      [] -> Left (show start ++ ": unterminated comment")
      '{':'-':cs -> go (advC (advC pos '{') '-') (depth + 1) cs
      '-':'}':cs ->
        if depth == 1 then lexRaw (advC (advC pos '-') '}') cs acc
        else go (advC (advC pos '-') '}') (depth - 1) cs
      '\n':cs -> go (nlPos pos) depth cs
      c:cs -> go (advC pos c) depth cs

-- | Lowercase id or reserved word.
lexName :: Pos -> Char -> String -> [RawTok] -> Either String [RawTok]
lexName pos c cs acc =
  let name = c : takeWhile isIdChar cs
      rest = dropWhile isIdChar cs
      k = if name `elem` reservedWords then RKW name else RKId name
  in simple pos name k rest acc

-- | Uppercase name, possibly qualified: M, M.N.X, M.x.
lexConName :: Pos -> Char -> String -> [RawTok] -> Either String [RawTok]
lexConName pos c cs acc = qualLoop pos [first] rest0
  where
    first = c : takeWhile isIdChar cs
    rest0 = dropWhile isIdChar cs
    qualLoop p segs rest = case rest of
      '.':d:more | isUpperChar d ->
        let seg = d : takeWhile isIdChar more
        in qualLoop p (segs ++ [seg]) (dropWhile isIdChar more)
      '.':d:more | isLowerChar d || d == '_' ->
        let leaf = d : takeWhile isIdChar more
            rest' = dropWhile isIdChar more
            modname = trimDot (concat (map (++ ".") segs))
            text = modname ++ "." ++ leaf
            sp = Span p (advanceN p text)
        in lexRaw (spanEnd sp) rest' (RawTok sp (RKQId modname leaf) : acc)
      '.':d:more | isSymChar d && d /= '.' ->
        let modname = trimDot (concat (map (++ ".") segs))
            op = d : takeWhile isSymChar more
            name = modname ++ "." ++ op
            kind = if d == ':' then RKConSym name else RKVarSym name
        in simple p name kind (dropWhile isSymChar more) acc
      _ ->
        let text = trimDot (concat (map (++ ".") (init segs ++ [last segs])))
            sp = Span p (advanceN p text)
        in lexRaw (spanEnd sp) rest (RawTok sp (RKCon text) : acc)
    trimDot s = take (length s - 1) s

lexNum :: Pos -> Char -> String -> [RawTok] -> Either String [RawTok]
lexNum pos c cs acc =
  let digits = c : takeWhile (\d -> isDigitChar d || d == '_') cs
      rest = dropWhile (\d -> isDigitChar d || d == '_') cs
      clean = filter (/= '_') digits
      -- Keep the validated decimal spelling all the way to C. Computing
      -- mantissa / 10^n in the host loses precision, and even a tiny source
      -- file could force construction of an enormous Integer exponent.
      floating text more = simple pos text (RKFloat (filter (/= '_') text)) more acc
      -- The bootstrap compiler itself uses machine integers. Retain a
      -- larger validated token verbatim for the target's Integer reader.
      integer base ds text more = simple pos text (case readIntB base ds of
        Just i -> RKInt i
        Nothing -> RKBig (filter (/= '_') text)) more acc
  in case lexExp rest of
    Just (exps, rest2) -> floating (digits ++ exps) rest2
    Nothing -> case rest of
      '.':d:_ | isDigitChar d ->
        let after1 = drop 1 rest
            frac = takeWhile (\x -> isDigitChar x || x == '_') after1
            after2 = drop (length frac) after1
            text = digits ++ "." ++ frac
        in case lexExp after2 of
          Just (exps, more) -> floating (text ++ exps) more
          Nothing -> floating text after2
      'x':h:_ | digits == "0" && isHexDigit h ->
        let hs0 = takeWhile (\x -> isHexDigit x || x == '_') (drop 1 rest)
            hs = filter (/= '_') hs0
            rest' = drop (length hs0) (drop 1 rest)
            text = "0x" ++ hs0
        in integer 16 hs text rest'
      'o':o:_ | digits == "0" && isOctDigit o ->
        let os0 = takeWhile (\x -> isOctDigit x || x == '_') (drop 1 rest)
            os = filter (/= '_') os0
            rest' = drop (length os0) (drop 1 rest)
            text = "0o" ++ os0
        in integer 8 os text rest'
      _ -> integer 10 clean digits rest

lexExp :: String -> Maybe (String, String)
lexExp s = case s of
  (e:r) | e == 'e' || e == 'E' -> case r of
    '+':ds -> mkExp "+" ds
    '-':ds -> mkExp "-" ds
    _ -> mkExp "" r
  _ -> Nothing
  where
    mkExp sign ds =
      let digits = takeWhile isDigitChar ds
      in if null digits then Nothing
         else Just ('e' : sign ++ digits, drop (length digits) ds)

readIntB :: Int -> String -> Maybe Int
readIntB radix = go 0
  where
    -- Accumulate negative digits so minBound itself is representable. Use
    -- minBound as a magnitude sentinel until the enclosing minus is known.
    limit = minBound :: Int
    cutoff = limit `quot` radix
    finalDigit = negate (limit `rem` radix)
    go acc [] = if acc == limit then Just limit else Just (negate acc)
    go acc (c:cs) =
      let d = digitVal c
      in if d >= radix || d < 0 || acc < cutoff || (acc == cutoff && d > finalDigit)
         then Nothing
         else go (acc * radix - d) cs

digitVal :: Char -> Int
digitVal c
  | isDigitChar c = fromEnum c - fromEnum '0'
  | c >= 'a' && c <= 'f' = fromEnum c - fromEnum 'a' + 10
  | c >= 'A' && c <= 'F' = fromEnum c - fromEnum 'A' + 10
  | otherwise = -1

isHexDigit :: Char -> Bool
isHexDigit c = isDigitChar c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

isOctDigit :: Char -> Bool
isOctDigit c = c >= '0' && c <= '7'

-- | '-' : line comment, or symbol (->, -->, -, ...).
lexMinus :: Pos -> String -> [RawTok] -> Either String [RawTok]
lexMinus pos cs acc = case cs of
  '-':rest ->
    if case rest of
         (d:_) -> isSymChar d
         [] -> False
    then lexSym pos '-' cs acc
    else
      let (_, r) = skipLine pos ('-':rest)
      in lexRaw pos r acc
  _ -> lexSym pos '-' cs acc

lexSym :: Pos -> Char -> String -> [RawTok] -> Either String [RawTok]
lexSym pos c cs acc =
  let str = c : takeWhile isSymChar cs
      rest = dropWhile isSymChar cs
  in case str of
    "->" -> simple pos str RKArrow rest acc
    "<-" -> simple pos str RKLArrow rest acc
    "=>" -> simple pos str RKFatArrow rest acc
    "::" -> simple pos str RKColon2 rest acc
    ".." -> simple pos str RKDotDot rest acc
    _ ->
      if c == ':' then simple pos str (RKConSym str) rest acc
      else simple pos str (RKVarSym str) rest acc

data Esc = EC Char | EGap | EAmp

-- | String literal (input after opening quote).
lexString :: Pos -> String -> [RawTok] -> Either String [RawTok]
lexString pos inp acc = go pos [] [] inp acc
  where
    go p raw dec s a = case s of
      [] -> Left (show p ++ ": unterminated string")
      '"':cs ->
        let text = "\"" ++ reverse raw ++ "\""
            sp = Span pos (advanceN pos text)
        in lexRaw (spanEnd sp) cs (RawTok sp (RKStr (reverse dec)) : a)
      '\\':cs -> case escapeRaw p cs of
        Left err -> Left err
        Right (er, raw', p', cs') -> case er of
          EC c -> go p' (reverse raw' ++ raw) (c : dec) cs' a
          _ -> go p' (reverse raw' ++ raw) dec cs' a
      '\n':_ -> Left (show p ++ ": newline in string (use a gap)")
      c:cs -> go (advC p c) (c : raw) (c : dec) cs a

-- | Escape sequence. Input after backslash.
-- Returns (result, raw-text-including-backslash, pos-after, rest).
escapeRaw :: Pos -> String -> Either String (Esc, String, Pos, String)
escapeRaw pos inp = case inp of
  'a':cs -> ok '\a' "a" cs
  'b':cs -> ok '\b' "b" cs
  'f':cs -> ok '\f' "f" cs
  'n':cs -> ok '\n' "n" cs
  'r':cs -> ok '\r' "r" cs
  't':cs -> ok '\t' "t" cs
  'v':cs -> ok '\v' "v" cs
  '\\':cs -> ok '\\' "\\" cs
  '"':cs -> ok '"' "\"" cs
  '\'':cs -> ok '\'' "'" cs
  '&':cs -> Right (EAmp, "\\&", advC pos '&', cs)
  '^':c:cs | c >= '@' && c <= '_' ->
    Right (EC (toEnum (fromEnum c - fromEnum '@')), ['\\', '^', c],
           advC (advC pos '^') c, cs)
  ' ':_ -> gapRun pos inp
  '\n':_ -> gapRun pos inp
  '\t':_ -> gapRun pos inp
  '\r':_ -> gapRun pos inp
  'x':_ -> numEsc 16 pos inp
  'o':_ -> numEsc 8 pos inp
  c:_ | isUpperChar c -> namedEsc pos inp
  c:_ | isDigitChar c -> numEsc 10 pos inp
  _ -> Left (show pos ++ ": bad escape")
  where
    ok c raw cs = Right (EC c, '\\' : raw, advanceN pos ('\\' : raw), cs)

-- | String gap: backslash whitespace* backslash.
gapRun :: Pos -> String -> Either String (Esc, String, Pos, String)
gapRun pos inp = go pos [] inp
  where
    go p raw s = case s of
      '\\':cs -> Right (EGap, '\\' : reverse raw ++ "\\", advC p '\\', cs)
      ' ':cs -> go (advC p ' ') (' ' : raw) cs
      '\n':cs -> go (nlPos p) ('\n' : raw) cs
      '\t':cs -> go (tabPos p) ('\t' : raw) cs
      '\r':cs -> go (advC p '\r') ('\r' : raw) cs
      _ -> Left (show p ++ ": bad string gap")

-- | Numeric escape: base 10/16/8. Input includes prefix char for 16/8.
numEsc :: Int -> Pos -> String -> Either String (Esc, String, Pos, String)
numEsc base pos inp =
  let prefix = case base of
        16 -> "x"
        8 -> "o"
        _ -> ""
      digitsIn = drop (length prefix) inp
      isBase c = let d = digitVal c in d >= 0 && d < base
      ds = takeWhile isBase digitsIn
      rest = dropWhile isBase digitsIn
      text = "\\" ++ prefix ++ ds
  in if null ds
     then Left (show pos ++ ": bad numeric escape")
     else
       let v = foldl (\a c -> min 1114112 (a * base + digitVal c)) 0 ds
       in if v > 1114111 || (v >= 55296 && v <= 57343)
          then Left (show pos ++ ": escape out of range")
          else Right (EC (toEnum v), text, advanceN pos text, rest)

-- | Symbolic control escapes: \NUL \SOH ... \DEL \SP.
namedEsc :: Pos -> String -> Either String (Esc, String, Pos, String)
namedEsc pos inp = go names
  where
    names =
      [ "NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "BEL", "BS", "HT"
      , "LF", "VT", "FF", "CR", "SO", "SI", "DLE", "DC1", "DC2", "DC3", "DC4"
      , "NAK", "SYN", "ETB", "CAN", "EM", "SUB", "ESC", "FS", "GS", "RS", "US"
      , "SP", "DEL" ]
    codes =
      [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19
      , 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 127]
    go [] = Left (show pos ++ ": unknown control escape")
    go (n : ns) =
      if take (length n) inp == n
      then Right (EC (toEnum (codeOf n)), '\\' : n, advanceN pos n, drop (length n) inp)
      else go ns
    codeOf n = head [c | (nm, c) <- zip names codes, nm == n]

-- | Char literal (input after opening quote).
lexCharLit :: Pos -> String -> [RawTok] -> Either String [RawTok]
lexCharLit pos inp acc = case inp of
  [] -> Left (show pos ++ ": unterminated char literal")
  '\\':cs -> case escapeRaw pos cs of
    Left err -> Left err
    Right (EC c, raw, _, cs') -> finish c raw cs' acc
    Right _ -> Left (show pos ++ ": bad char escape")
  c:cs -> finish c [c] cs acc
  where
    finish c raw cs a = case cs of
      '\'':rest ->
        let text = "'" ++ raw ++ "'"
            sp = Span pos (advanceN pos text)
        in lexRaw (spanEnd sp) rest (RawTok sp (RKChar c) : a)
      _ -> Left (show pos ++ ": bad char literal")

-- Layout pass -----------------------------------------------------------

-- | Compute beginning-of-line flags.
bolFlags :: [RawTok] -> [Bool]
bolFlags toks = True : zipWith f (map rawSpan toks) (map rawSpan (drop 1 toks))
  where
    rawSpan (RawTok s _) = s
    f prev cur = posLine (spanStart cur) > posLine (spanEnd prev)

data Ctx = CParen | CBrace | CLetBrace | CLay Int String

dummySpan :: Span
dummySpan = Span (Pos 0 0) (Pos 0 0)

addLayout :: [RawTok] -> [Token]
addLayout toks = case toks of
  [] -> [TVLCurly dummySpan 1, TVRCurly dummySpan, TEof dummySpan]
  RawTok sp k : _
    | implicitModule k ->
        let ind = posCol (spanStart sp)
        in go [CLay ind "module"] zipped [TVLCurly sp ind]
    | otherwise -> go [] zipped []
  where
    zipped = zip (bolFlags toks) toks
    implicitModule (RKW "module") = False
    implicitModule (RKP '{') = False
    implicitModule _ = True
    go ctx ts acc = case ts of
      [] ->
        let layCtx = [c | c@(CLay _ _) <- ctx]
            end = case acc of
              tok:_ -> spanEnd (tokSpan tok)
              [] -> Pos 1 1
            finish = Span end end
            closers = map (const (TVRCurly finish)) layCtx
        in reverse acc ++ closers ++ [TEof finish]
      (bol, RawTok sp k) : rest ->
        let c = posCol (spanStart sp)
            (ctx0, pre) = if bol then lineStart ctx c else (ctx, [])
        in case k of
          RKW "in" ->
            let (ctx1, closers) = popForIn ctx
                out = closers ++ [mkTok sp k]
            in go ctx1 rest (reverse out ++ acc)
          RKW w | w == "then" || w == "else" ->
            go ctx0 rest (mkTok sp k : filter notSemi (reverse pre) ++ acc)
          RKP ')' -> closeParenish ctx0 CParen rest sp k pre acc
          RKP ']' -> closeParenish ctx0 CParen rest sp k pre acc
          RKP '}' -> closeParenish ctx0 CBrace rest sp k pre acc
          RKP ',' ->
            -- A comma delimiting tuple elements, list items or record
            -- fields also terminates implicit case/do blocks in the item.
            let (outer,closes) = closeForComma ctx
            in go outer rest (mkTok sp k : closes ++ acc)
          RKP '(' -> go (CParen : ctx0) rest (mkTok sp k : reverse pre ++ acc)
          RKP '[' -> go (CParen : ctx0) rest (mkTok sp k : reverse pre ++ acc)
          RKP '{' ->
            let outer = case acc of
                  TKw _ "let" : _ -> CLetBrace : ctx0
                  _ -> ctx0
            in go (CBrace : outer) rest (mkTok sp k : reverse pre ++ acc)
          RKW "where" ->
            let (ctxW, closers) = closeForWhere c ctx0
                (toks1, ctx1) = openLayout ctxW "where" sp rest
                out = pre ++ closers ++ [mkTok sp k] ++ toks1
            in go ctx1 rest (reverse out ++ acc)
          RKW w | w == "let" || w == "do" || w == "of" ->
            let (toks1, ctx1) = openLayout ctx0 w sp rest
                out = pre ++ [mkTok sp k] ++ toks1
            in go ctx1 rest (reverse out ++ acc)
          RKW "case" -> case acc of
            TVarSym _ "\\" : _ -> case openLayout ctx0 "of" sp rest of
              (opens,next) -> go next rest (reverse (pre ++ [mkTok sp k] ++ opens) ++ acc)
            _ -> go ctx0 rest (mkTok sp k : reverse pre ++ acc)
          RKQId _ "do" -> case openLayout ctx0 "do" sp rest of
            (opens, next) -> go next rest (reverse (pre ++ [mkTok sp k] ++ opens) ++ acc)
          _ -> go ctx0 rest (mkTok sp k : reverse pre ++ acc)
    notSemi (TVSemi _) = False
    notSemi _ = True
    closeForComma original = seek original []
      where
        seek (CLay _ k:cs) done | k == "of" || k == "do" = seek cs (TVRCurly dummySpan:done)
        seek cs@(CParen:_) done = (cs,done)
        seek cs@(CBrace:_) done = (cs,done)
        seek _ _ = (original,[])
    closeParenish ctx want rst sp k pre acc =
      let (ctx2, closers) = popUntil want ctx
          out = pre ++ closers ++ [mkTok sp k]
      -- An explicit let's closing brace has already ended the binding
      -- group. Its `in` must not pop an enclosing implicit let or module.
      in case (ctx2,rst) of
        (CLetBrace:outer,(_,RawTok loc (RKW "in")):more) ->
          go outer more (TKw loc "in" : reverse out ++ acc)
        (CLetBrace:outer,_) -> go outer rst (reverse out ++ acc)
        _ -> go ctx2 rst (reverse out ++ acc)

-- | Pop layout contexts with indent > c, emitting virtual '}' tokens;
-- emit virtual ';' if a block continues at exactly c.
lineStart :: [Ctx] -> Int -> ([Ctx], [Token])
lineStart ctx c = pop ctx []
  where
    pop [] done = ([], reverse done)
    pop (CLay i o : cs) done
      | c < i = pop cs (TVRCurly dummySpan : done)
      | c == i = (CLay i o : cs, reverse (TVSemi dummySpan : done))
    pop cs done = (cs, reverse done)

popUntil :: Ctx -> [Ctx] -> ([Ctx], [Token])
popUntil want = goP []
  where
    goP done ctx = case ctx of
      [] -> ([], [])
      c:cs
        | sameCtx c want -> (cs, reverse done)
        | otherwise -> case c of
            CLay _ _ -> goP (TVRCurly dummySpan : done) cs
            _ -> (c : cs, reverse done)   -- mismatched; parser reports
    sameCtx CParen CParen = True
    sameCtx CBrace CBrace = True
    sameCtx _ _ = False

popForIn :: [Ctx] -> ([Ctx], [Token])
popForIn = goP []
  where
    goP done ctx = case ctx of
      [] -> ([], reverse done)
      CLay _ "let" : cs -> (cs, reverse done ++ [TVRCurly dummySpan])
      CLay _ _ : cs -> goP (TVRCurly dummySpan : done) cs
      c : cs -> (c : cs, reverse done)

-- At the alternatives' indentation `where` cannot start another alternative.
-- A more deeply indented `where` belongs to the last alternative itself.
closeForWhere :: Int -> [Ctx] -> ([Ctx], [Token])
closeForWhere col ctx = case ctx of
  CLay _ "do" : cs -> (cs, [TVRCurly dummySpan])
  CLay i "of" : cs | col == i -> (cs, [TVRCurly dummySpan])
  _ -> (ctx, [])

-- | Handle where/let/do/of: decide whether an implicit block opens.
openLayout :: [Ctx] -> String -> Span -> [(Bool, RawTok)] -> ([Token], [Ctx])
openLayout ctx w sp rest = case rest of
  [] -> (emptyBlock sp, ctx)
  ((_, RawTok sp2 k) : _) -> case k of
    RKP '{' -> ([], ctx)          -- explicit braces follow
    RKP '}' -> (emptyBlock sp, ctx)
    RKP ')' -> (emptyBlock sp, ctx)
    RKP ']' -> (emptyBlock sp, ctx)
    RKW "in" -> (emptyBlock sp, ctx)
    _ ->
      let ind = posCol (spanStart sp2)
      in ([TVLCurly sp2 ind], CLay ind w : ctx)
  where
    emptyBlock s = [TVLCurly s 0, TVRCurly s]

mkTok :: Span -> RawKind -> Token
mkTok sp k = case k of
  RKId s -> TId sp s
  RKCon s -> TCon sp s
  RKQId m s -> TQId sp m s
  RKVarSym s -> TVarSym sp s
  RKConSym s -> TConSym sp s
  RKInt i -> TIntLit sp i
  RKBig digits -> TBigLit sp digits
  RKChar c -> TCharLit sp c
  RKStr s -> TStrLit sp s
  RKFloat d -> TFloatLit sp d
  RKW s -> TKw sp s
  RKP c -> TPunc sp c
  RKArrow -> TArrow sp
  RKLArrow -> TLArrow sp
  RKFatArrow -> TFatArrow sp
  RKColon2 -> TColon2 sp
  RKDotDot -> TDotDot sp
