-- Recursive-descent parser: [Token] -> HsModule.

module Uhs.Parse where

import Uhs.SrcLoc
import Uhs.Lex
import Uhs.Ast
import Uhs.Pass

type P a = Pass [Token] a

pfail :: String -> P a
pfail msg = Pass (\ts -> Left (atToken ts))
  where
    atToken [] = "eof: " ++ msg
    atToken (t:ts)
      | posLine (spanStart (tokSpan t)) == 0 = atToken ts
      | otherwise = show (spanStart (tokSpan t)) ++ ": " ++ msg

-- | Apply parser; on failure backtrack and try second.
-- Keeps the error of whichever alternative got furthest through the token
-- stream (by token count), which points at the real problem.
palt :: P a -> P a -> P a
palt a b = Pass (\ts -> case runPass a ts of
  Left ea -> case runPass b ts of
    Left eb -> Left (worseError ea eb)
    Right r -> Right r
  Right r -> Right r)

worseError :: String -> String -> String
worseError ea eb =
  let la = errorPos ea
      lb = errorPos eb
  in if later lb la then eb
     else ea
  where
    later (a,b) (c,d) = a > c || (a == c && b > d)
    errorPos s = case digits 0 s of
      (n, ':':rest) -> (n, fst (digits 0 rest))
      _ -> (0,0)
    digits n (c:cs) | c >= '0' && c <= '9' = digits (n*10 + fromEnum c - 48) cs
    digits n rest = (n,rest)

palts :: [P a] -> P a
palts = foldr palt (pfail "no alternative")

eofSpan :: Span
eofSpan = Span (Pos 0 0) (Pos 0 0)

peek :: P Token
peek = inspect (\ts -> case ts of { (t:_) -> t; [] -> TEof eofSpan })

advance :: P Token
advance = Pass (\ts -> case ts of { (t:rest) -> Right (t, rest); [] -> Right (TEof eofSpan, []) })

-- Consumption and lookahead must agree on the token spelling.
expect :: String -> P Bool -> P Span
expect text test = do
  ok <- test
  if ok then fmap tokSpan advance else pfail ("expected '" ++ text ++ "'")

pKw :: String -> P Span
pKw w = expect w (pIsKw w)

pPunc :: Char -> P Span
pPunc c = expect [c] (pIsPunc c)

pSym :: String -> P Span
pSym w = expect w (pIsSym w)

pIsKw :: String -> P Bool
pIsKw w = do
  t <- peek
  pure (case t of
    TKw _ w' -> w' == w
    _ -> False)

pIsPunc :: Char -> P Bool
pIsPunc c = do
  t <- peek
  pure (case t of
    TPunc _ c' -> c' == c
    _ -> False)

pIsSym :: String -> P Bool
pIsSym w = do
  t <- peek
  pure (case t of
    TVarSym _ w' -> w' == w
    TConSym _ w' -> w' == w
    TDotDot _ -> w == ".."
    TColon2 _ -> w == "::"
    TArrow _ -> w == "->"
    TLArrow _ -> w == "<-"
    TFatArrow _ -> w == "=>"
    _ -> False)

pIsColon2 :: P Bool
pIsColon2 = pIsSym "::"

pArrow :: P Span
pArrow = pSym "->"

pIsArrow :: P Bool
pIsArrow = pIsSym "->"

pLArrow :: P Span
pLArrow = pSym "<-"

-- | One or more, separated by a consuming separator.
pSomeC :: P Span -> P a -> P [a]
pSomeC sep p = do
  x <- p
  go [x]
  where
    go acc = palts
      [ do
        _ <- sep
        y <- p
        go (y : acc)
      , pure (reverse acc) ]

-- | Zero or more, separated by a consuming separator.
pManyC :: P Span -> P a -> P [a]
pManyC sep p = palts [pSomeC sep p, pure []]

-- | Zero or more adjacent items, no separator; cont=True means keep going.
pManyA :: P Bool -> P a -> P [a]
pManyA cont p = go []
  where
    go acc = do
      b <- cont
      if b
      then do
        x <- p
        go (x : acc)
      else pure (reverse acc)

-- | One or more adjacent items; cont=True means keep going.
pSomeA :: P Bool -> P a -> P [a]
pSomeA cont p = do
  x <- p
  rest <- pManyA cont p
  pure (x : rest)

-- | Zero or more items in a layout/brace block: optional semis between
-- items (and before the closer); stop=True means at end.
pManyB :: P Bool -> P a -> P [a]
pManyB stop = pManyA (pOptSemi >> fmap not stop)

-- | { ... } — explicit or layout-generated braces.
pBraces :: P a -> P a
pBraces inner = do
  _ <- palts [pPunc '{', pVLCurly]
  pOptSemi
  a <- inner
  pOptSemi
  _ <- palts [pPunc '}', pVRCurly]
  pure a

pVLCurly :: P Span
pVLCurly = do
  t <- peek
  case t of
    TVLCurly s _ -> advance >> pure s
    _ -> pfail "expected block start"

pVRCurly :: P Span
pVRCurly = do
  t <- peek
  case t of
    TVRCurly s -> advance >> pure s
    _ -> pfail "expected block end"

pOptSemi :: P ()
pOptSemi = do
  t <- peek
  case t of
    TVSemi _ -> advance >> pOptSemi
    TPunc _ ';' -> advance >> pOptSemi
    _ -> pure ()

-- Identifiers -----------------------------------------------------------

pId :: P (Span, String)
pId = do
  t <- peek
  case t of
    TId s n -> advance >> pure (s, n)
    _ -> pfail "expected identifier"

pConId :: P (Span, String)
pConId = do
  t <- peek
  case t of
    TCon s n -> advance >> pure (s, n)
    _ -> pfail "expected constructor name"

pQVar :: P (Span, QName)
pQVar = do
  t <- peek
  case t of
    TId s n -> advance >> pure (s, [n])
    TQId s m n -> advance >> pure (s, [m, n])
    _ -> pfail "expected variable"

pQCon :: P (Span, QName)
pQCon = do
  t <- peek
  case t of
    TCon s n -> advance >> pure (s, [n])
    TQCon s m n -> advance >> pure (s, [m, n])
    _ -> pfail "expected constructor"

pQName :: P (Span, QName)
pQName = do
  t <- peek
  case t of
    TId s n -> advance >> pure (s, [n])
    TQId s m n -> advance >> pure (s, [m, n])
    TCon s n -> advance >> pure (s, [n])
    TQCon s m n -> advance >> pure (s, [m, n])
    _ -> pfail "expected name"

-- | Any name token (for operator sigs etc).
pSymName :: P (Span, String)
pSymName = do
  t <- peek
  case t of
    TVarSym s n -> advance >> pure (s, n)
    TConSym s n -> advance >> pure (s, n)
    TId s n -> advance >> pure (s, n)
    TCon s n -> advance >> pure (s, n)
    _ -> pfail "expected name"

-- Operators in member lists use an extra pair of parentheses, as in
-- C((<+>),combine). The surrounding parentheses belong to the class.
pMemberName :: P (Span,String)
pMemberName = pSymName `palt` (do
  _ <- pPunc '('
  named <- pSymName
  _ <- pPunc ')'
  pure named)

-- Module -----------------------------------------------------------------

parseModule :: [Token] -> Either String HsModule
parseModule toks = case runPass pModule toks of
  Left e -> Left (delimiterError toks [] e)
  Right (m, _) -> Right m

-- On a parse failure, locate the actual unmatched token. This runs on
-- lexed punctuation, so delimiters in comments and literals are ignored.
delimiterError :: [Token] -> [(Span,Char,Char)] -> String -> String
delimiterError [] [] original = original
delimiterError [] ((sp,open,close):_) _ = show sp ++ ": unclosed delimiter '" ++ [open]
  ++ "'\nhelp: add a matching '" ++ [close] ++ "' to close this group"
delimiterError (TPunc sp c:ts) stack original = case lookup c [('(',')'),('[',']'),('{','}')] of
  Just close -> delimiterError ts ((sp,c,close):stack) original
  Nothing | c `elem` ")]}" -> case stack of
    [] -> show sp ++ ": unexpected closing delimiter '" ++ [c] ++ "'"
    (_,_,expected):rest -> if c == expected then delimiterError ts rest original
      else show sp ++ ": mismatched closing delimiter '" ++ [c]
        ++ "'\nhelp: replace it with '" ++ [expected] ++ "'"
  _ -> delimiterError ts stack original
delimiterError (_:ts) stack original = delimiterError ts stack original

pModule :: P HsModule
pModule = do
  isM <- pIsKw "module"
  (mname, exports, imports, decls) <-
    if isM
    then do
      _ <- pKw "module"
      (_, n) <- pQCon
      ex <- pExports
      _ <- pKw "where"
      (is, ds) <- pBraces pBody
      pure (Just (modNameOf n), ex, is, ds)
    else do
      (is, ds) <- pBraces pBody
      pure (Nothing, [], is, ds)
  pcheckEof
  pure (HsModule eofSpan mname exports imports decls)
  where
    modNameOf [n] = n
    modNameOf [m, n] = m ++ "." ++ n
    modNameOf _ = "?"
    pBody = do
      is <- pImports
      ds <- pDecls
      pure (is, ds)

pcheckEof :: P ()
pcheckEof = do
  t <- peek
  case t of
    TEof _ -> pure ()
    TVRCurly _ -> pure ()
    _ -> pfail ("unexpected token: " ++ showToken t)

pExports :: P [HsExport]
pExports = do
  b <- pIsPunc '('
  if not b then pure [] else do
    _ <- pPunc '('
    es <- pManyC (pPunc ',') pExport
    trailing <- pIsPunc ','
    _ <- if trailing && not (null es) then advance >> pure () else pure ()
    _ <- pPunc ')'
    pure (if null es then [HsExportEmpty] else es)
  where
    pExport = palts
      [ do
        sp <- pKw "module"
        (_, n) <- pConId
        pure (HsExportModule sp n)
      , do
        (sp, n) <- pId
        pure (HsExportVar sp n)
      , do
        _ <- pPunc '('
        (sp, n) <- pSymName
        _ <- pPunc ')'
        pure (HsExportVar sp n)
      , do
        (sp, n) <- pConId
        isPar <- pIsPunc '('
        if not isPar then pure (HsExportCon sp n Nothing) else do
          _ <- pPunc '('
          isDD <- pIsSym ".."
          subs <- if isDD
            then do
              _ <- pSym ".."
              pure (Just [Nothing])
            else do
              ss <- pManyC (pPunc ',') pMemberName
              pure (Just (map (Just . snd) ss))
          _ <- pPunc ')'
          pure (HsExportCon sp n subs) ]

-- Imports -----------------------------------------------------------------

pImports :: P [HsImport]
pImports = go []
  where
    go acc = do
      pOptSemi
      b <- pIsKw "import"
      if not b then pure (reverse acc) else do
        imp <- pImport
        go (imp : acc)

pImport :: P HsImport
pImport = do
  s <- pKw "import"
  q0 <- pWordIs "qualified"
  _ <- if q0 then advance >> pure eofSpan else pure eofSpan
  (_, m) <- pConId
  q1 <- pWordIs "qualified"
  _ <- if q1 then advance >> pure eofSpan else pure eofSpan
  isAs <- pWordIs "as"
  alias <- if isAs
    then do
      _ <- advance
      (_, a) <- pConId
      pure (Just a)
    else pure Nothing
  spec <- pImportSpec
  pure (HsImport s (q0 || q1) m alias spec)

-- | Word test: matches reserved keywords AND plain identifiers
-- (qualified/as/hiding are not reserved).
pWordIs :: String -> P Bool
pWordIs w = do
  t <- peek
  pure (case t of
    TKw _ w' -> w' == w
    TId _ w' -> w' == w
    _ -> False)

pImportSpec :: P ImpSpec
pImportSpec = do
  isHiding <- pWordIs "hiding"
  if isHiding
  then do
    _ <- advance
    _ <- pPunc '('
    subs <- pManyC (pPunc ',') pImpSub
    _ <- pPunc ')'
    pure (ImpHiding subs)
  else do
    b <- pIsPunc '('
    if not b then pure ImpAll else do
      _ <- pPunc '('
      subs <- pManyC (pPunc ',') pImpSub
      _ <- pPunc ')'
      pure (ImpList subs)

pImpSub :: P ImpSub
pImpSub = palts
  [ do
    t <- peek
    case t of
      TCon _ _ -> do
        (_, n) <- pConId
        isPar <- pIsPunc '('
        if not isPar
        then pure (ImpSubName n)
        else do
          _ <- pPunc '('
          isDD <- pIsSym ".."
          r <- if isDD
          then do
            _ <- pSym ".."
            _ <- pPunc ')'
            pure (ImpSubAll n)
          else do
            ns <- pManyC (pPunc ',') pMemberName
            _ <- pPunc ')'
            pure (ImpSubSome n (map snd ns))
          pure r
      TPunc _ '(' -> do
        _ <- advance
        (_,n) <- pSymName
        _ <- pPunc ')'
        pure (ImpSubName n)
      _ -> do
        (_, n) <- pSymName
        pure (ImpSubName n)
  , do
    _ <- pSym ".."
    pfail "bare (..) not allowed here" ]

-- Declarations -------------------------------------------------------------

pDecls :: P [HsDecl]
pDecls = do
  pOptSemi
  go []
  where
    go acc = do
      b <- atDeclEnd
      if b
      then pure (reverse acc)
      else do
        d <- pDecl
        pOptSemi
        go (d : acc)
    atDeclEnd = do
      t <- peek
      pure (case t of
        TEof _ -> True
        TVRCurly _ -> True
        TPunc _ '}' -> True
        _ -> False)

pDecl :: P HsDecl
pDecl = do
  t <- peek
  case t of
    TKw _ "type" -> pTypeDecl
    TKw _ "data" -> pDataDecl
    TKw _ "newtype" -> pNewtypeDecl
    TKw _ "class" -> pClassDecl
    TKw _ "instance" -> pInstanceDecl
    TKw _ "deriving" -> pStandaloneDeriving
    TKw _ "foreign" -> pForeign
    TKw _ "infix" -> pFixity "infix"
    TKw _ "infixl" -> pFixity "infixl"
    TKw _ "infixr" -> pFixity "infixr"
    TKw _ "default" -> pDefaultDecl
    _ -> pBinding

pTypeDecl :: P HsDecl
pTypeDecl = do
  s <- pKw "type"
  (_, n) <- pConId
  tvs <- pTyVars
  _ <- pSym "="
  ty <- pType
  pure (HsTypeDecl s n tvs ty)

pTyVars :: P [String]
pTyVars = pManyA atTyVar (do
  t <- peek
  case t of
    TId _ n -> advance >> pure n
    _ -> pfail "type variable")
  where
    atTyVar = do
      t <- peek
      pure (case t of
        TId _ _ -> True
        _ -> False)

-- | Optional context: "C =>" or "(C1, C2) =>".
pOptContext :: P (Maybe HsContext)
pOptContext = palts
  [ do
    ctx <- palts
      [ do
        _ <- pPunc '('
        ts <- pSomeC (pPunc ',') pType
        _ <- pPunc ')'
        _ <- pSym "=>"
        pure ts
      , do
        t <- pType
        _ <- pSym "=>"
        pure [t] ]
    -- Consecutive outer contexts (C a => D b => ...) have the same
    -- scope and evidence order as a single comma-separated context.
    next <- pOptContext
    pure (Just (HsContext (case next of
      Nothing -> ctx
      Just (HsContext more) -> ctx ++ more)))
  , pure Nothing ]

pConDecls :: P [HsConDecl]
pConDecls = pSomeC (pSym "|") pConDecl

pConDecl :: P HsConDecl
pConDecl = do
  (sp, n) <- pConId
  isBrace <- pIsPunc '{'
  if isBrace
  then do
    fields <- pBraces (pSomeC (pPunc ',') pField)
    pure (HsRecConDecl sp n (concat fields))
  else do
    tys <- pManyA atTypeEnd pTypeAtom
    pure (HsConDecl sp n tys)
  where
    atTypeEnd = do
      t <- peek
      pure (case t of
        TVarSym _ "|" -> False
        TVarSym _ "=" -> False
        TKw _ "deriving" -> False
        TVSemi _ -> False
        TVRCurly _ -> False
        TPunc _ '}' -> False
        TEof _ -> False
        _ -> True)

pField :: P [(String, HsType)]
pField = do
  ns <- pSomeC (pPunc ',') pId
  _ <- pSym "::"
  ty <- pType
  pure [(n,ty) | (_,n) <- ns]

pDerivings :: P [HsType]
pDerivings = do
  b <- pIsKw "deriving"
  if not b then pure [] else do
    _ <- pKw "deriving"
    palts
      [ do
        _ <- pPunc '('
        pOptSemi
        ns <- pManyC (pPunc ',') pBType
        _ <- pPunc ')'
        pure ns
      , do
        n <- pBType
        pure [n] ]

pDataDecl :: P HsDecl
pDataDecl = do
  s <- pKw "data"
  ctx <- pOptContext
  (_, n) <- pConId
  tvs <- pTyVars
  defined <- pIsSym "="
  cons <- if defined then pSym "=" >> pConDecls else pure []
  deriv <- pDerivings
  pure (HsDataDecl s ctx n tvs cons deriv)

pNewtypeDecl :: P HsDecl
pNewtypeDecl = do
  s <- pKw "newtype"
  ctx <- pOptContext
  (_, n) <- pConId
  tvs <- pTyVars
  _ <- pSym "="
  cons <- pConDecls
  deriv <- pDerivings
  case cons of
    [c] -> pure (HsNewtypeDecl s ctx n tvs c deriv)
    _ -> pfail "newtype must have exactly one constructor"

pClassDecl :: P HsDecl
pClassDecl = do
  s <- pKw "class"
  ctx <- pOptContext
  (_, cn) <- pConId
  tvs <- pTyVars
  isBar <- pIsSym "|"
  if isBar then pfail "functional dependencies not supported" else pure ()
  isW <- pIsKw "where"
  decls <- if isW
    then do
      _ <- pKw "where"
      pBraces pDecls
    else pure []
  pure (HsClassDecl s ctx cn tvs decls)

pInstanceDecl :: P HsDecl
pInstanceDecl = do
  s <- pKw "instance"
  ctx <- pOptContext
  ty <- pType
  isW <- pIsKw "where"
  decls <- if isW
    then do
      _ <- pKw "where"
      pBraces pDecls
    else pure []
  pure (HsInstDecl s ctx ty decls)

pStandaloneDeriving :: P HsDecl
pStandaloneDeriving = do
  s <- pKw "deriving"
  _ <- pKw "instance"
  ctx <- pOptContext
  ty <- pType
  pure (HsDerivingDecl s ctx ty)

pFixity :: String -> P HsDecl
pFixity kw = do
  s <- pKw kw
  t <- peek
  prec <- case t of
    TIntLit _ i -> advance >> pure i
    _ -> pure 9
  let operator = do
        backtick <- pIsPunc '`'
        if backtick then fmap (last . snd) pExpOp else fmap snd pSymName
  ns <- pSomeC (pPunc ',') operator
  pure (HsInfixDecl s kw prec ns)

pDefaultDecl :: P HsDecl
pDefaultDecl = do
  s <- pKw "default"
  _ <- pPunc '('
  pOptSemi
  tys <- pManyC (pPunc ',') pType
  _ <- pPunc ')'
  pure (HsDefaultDecl s tys)

pForeign :: P HsDecl
pForeign = do
  _ <- pKw "foreign"
  isImp <- pIsKw "import"
  isExp <- pWordIs "export"
  if isImp
  then do
    s <- pKw "import"
    (_, conv) <- pId
    uns <- pWordIs "unsafe"
    safe <- pWordIs "safe"
    _ <- if uns || safe then advance >> pure () else pure ()
    t <- peek
    nm <- case t of
      TStrLit _ n -> advance >> pure (Just n)
      _ -> pure Nothing
    (_, n) <- pSymName
    _ <- pSym "::"
    ty <- pType
    pure (HsForeignImport s conv (maybe n id nm) n ty)
  else if isExp
  then do
    s <- fmap tokSpan advance
    (_, conv) <- pId
    t <- peek
    nm <- case t of
      TStrLit _ n -> advance >> pure (Just n)
      _ -> pure Nothing
    (_, n) <- pSymName
    _ <- pSym "::"
    ty <- pType
    pure (HsForeignExport s conv (maybe n id nm) ty)
  else pfail "expected 'import' or 'export' after foreign"

-- Bindings -------------------------------------------------------------

-- | Operator token that can appear in expression/pattern chains.
isChainOp :: Token -> Bool
isChainOp t = case t of
  TVarSym _ s -> not (s `elem` chainReserved)
  TConSym _ _ -> True
  TPunc _ '`' -> True
  _ -> False

chainReserved :: [String]
chainReserved = ["=", "|", "@", "~", "!"]

-- Bang patterns at the start of an argument use a tight prefix bang.
-- In expressions, and between separated patterns, (!) is an operator.
isExpressionOp :: Token -> Bool
isExpressionOp (TVarSym _ "!") = True
isExpressionOp t = isChainOp t

infixBang :: P Bool
infixBang = Pass (\ts -> case ts of
  TVarSym sp "!":next:_ -> Right (spanEnd sp /= spanStart (tokSpan next),ts)
  _ -> Right (False,ts))

-- | Type signature or function/pattern binding.
pBinding :: P HsDecl
pBinding = palts
  [ do
    (s, ns) <- pNameList
    _ <- pSym "::"
    ctx <- pOptContext
    ty <- pType
    pure (HsTypeSig s (map snd ns) ctx ty)
  , pBind ]

pNameList :: P (Span, [(Span, String)])
pNameList = do
  names <- pSomeC (pPunc ',') pMemberName
  pure (fst (head names), names)

-- | Function or pattern binding.
pBind :: P HsDecl
pBind = pPrefixBind `palt` pParenInfixBind `palt` pGeneralBind

-- An infix function head can be followed by more arguments, e.g.
-- (f .: g) x y = f (g x y). Constructor operators are pattern bindings.
pParenInfixBind :: P HsDecl
pParenInfixBind = do
  sp <- pPunc '('
  a <- pAPat
  t <- peek
  name <- case t of
    TVarSym _ n | isChainOp t -> advance >> pure n
    TPunc _ '`' -> fmap (last . snd) pExpOp
    _ -> pfail "expected function operator"
  b <- pAPat
  _ <- pPunc ')'
  ps <- pPatsUntilEnd
  rhs <- pRhs
  pure (HsFunBind sp [HsMatch sp name (a:b:ps) rhs])

pPrefixBind :: P HsDecl
pPrefixBind = do
  t <- peek
  case t of
    TPunc _ '(' -> do
      _ <- pPunc '('
      (_, n) <- pSymName
      _ <- pPunc ')'
      pats <- pPatsUntilEnd
      rhs <- pRhs
      pure (HsFunBind (tokSpan t) [HsMatch (tokSpan t) n pats rhs])
    _ -> pfail "expected parenthesized operator"

pGeneralBind :: P HsDecl
pGeneralBind = do
      a0 <- pPatOperand
      t2 <- peek
      bangOp <- infixBang
      if isCons t2 then do
        _ <- advance
        right <- pPat
        rhs <- pRhs
        pure (HsPatBind (patSpan a0) (PInfix (tokSpan t2) a0 [":"] right) rhs)
      else if isChainOp t2 || bangOp
        then pInfixBind a0
        else do
          more <- pPatsUntilEnd
          case a0 of
            PVar _ n ->
              if null more
              then do
                rhs <- pRhs
                pure (HsPatBind (patSpan a0) a0 rhs)
              else do
                rhs <- pRhs
                pure (HsFunBind (patSpan a0) [HsMatch (patSpan a0) n more rhs])
            _ ->
              if null more
              then do
                rhs <- pRhs
                pure (HsPatBind (patSpan a0) a0 rhs)
               else pfail "pattern bindings cannot have multiple patterns"
  where
    isCons (TConSym _ ":") = True
    isCons _ = False

-- | Infix definition:  pat op pat [pats] = rhs
pInfixBind :: HsPat -> P HsDecl
pInfixBind a0 = do
  t <- peek
  op <- case t of
    TVarSym _ s -> advance >> pure s
    TConSym _ s -> advance >> pure s
    TPunc _ '`' -> do
      _ <- pPunc '`'
      (_, n) <- pId
      _ <- pPunc '`'
      pure n
    _ -> pfail "expected operator"
  a1 <- pPatOperand
  extra <- pPatsUntilEnd
  rhs <- pRhs
  pure (HsFunBind (patSpan a0)
                  [HsMatch (patSpan a0) op ([a0, a1] ++ extra) rhs])

pPatsUntilEnd :: P [HsPat]
pPatsUntilEnd = pManyA atEnd pAPat
  where
    atEnd = do
      t <- peek
      pure (not (case t of
        TVarSym _ s | s `elem` ["=", "|"] -> True
        TVSemi _ -> True
        TVRCurly _ -> True
        TEof _ -> True
        TKw _ "where" -> True
        _ -> False))

patSpan :: HsPat -> Span
patSpan p = case p of
  PVar s _ -> s
  PCon s _ _ -> s
  PRecord s _ _ _ -> s
  PInfix s _ _ _ -> s
  PInfixChain s _ _ -> s
  PIntLit s _ -> s
  PNegInt s _ -> s
  PCharLit s _ -> s
  PStrLit s _ -> s
  PWild s -> s
  PTuple s _ -> s
  PList s _ -> s
  PAs s _ _ -> s
  PTilde s _ -> s
  PBang s _ -> s

rhsSpan :: HsRhs -> Span
rhsSpan r = case r of
  HsUnRhs _ _ -> eofSpan
  HsGuardRhs s _ _ -> s
  HsTrialRhs s _ _ -> s

-- | Right-hand side: = expr | | guards, each with optional where.
pRhs :: P HsRhs
pRhs = pRhsWith (pSym "=")

pRhsWith :: P Span -> P HsRhs
pRhsWith sep = do
  isBar <- pIsSym "|"
  if isBar
  then do
    gs <- pSomeA (pIsSym "|") (pGuardPair sep)
    ws <- pWhere
    case gs of
      (sp, _, _) : _ -> pure (guardedRhs sp gs ws)
      [] -> pfail "expected guard"
  else do
    _ <- sep
    e <- pExpr
    ws <- pWhere
    pure (HsUnRhs e ws)

pGuardPair :: P Span -> P (Span, [HsStmt], HsExpr)
pGuardPair sep = do
  sp <- pSym "|"
  g <- pSomeC (pPunc ',') pStmt
  _ <- sep
  e <- pExpr
  pure (sp, g, e)

-- A failed guard must leave its pattern bindings out of scope for the
-- next guard. Bind the fallback outside the nested cases and share it.
-- Preserve the simpler representation for boolean-only worker kernels.
guardedRhs :: Span -> [(Span,[HsStmt],HsExpr)] -> [HsDecl] -> HsRhs
guardedRhs sp branches ds =
  let simple = [(s,g,e) | (s,[HsExprStmt _ g],e) <- branches]
  in if length simple == length branches then HsGuardRhs sp simple ds
     else HsTrialRhs sp (foldr branch (HsList sp []) branches) ds
  where
    branch (s,qs,e) fallback =
      let name = "\0guardNext"
          def = HsPatBind s (PVar s name) (HsUnRhs fallback [])
          no = HsVar s [name]
          step (HsExprStmt p g) yes = HsIf p g yes no
          step (HsLetStmt p bs) yes = HsLet p bs yes
          step (HsGenStmt p pat x) yes = HsCase p x
            [HsAlt p pat (HsUnRhs yes []) [],HsAlt p (PWild p) (HsUnRhs no []) []]
      in HsLet s [def] (foldr step (HsList s [e]) qs)

pWhere :: P [HsDecl]
pWhere = do
  b <- pIsKw "where"
  if not b then pure [] else do
    _ <- pKw "where"
    pBraces pDecls

-- Patterns ---------------------------------------------------------------

atAtomStart :: P Bool
atAtomStart = do
  t <- peek
  pure (case t of
    TId _ _ -> True
    TQId _ _ _ -> True
    TCon _ _ -> True
    TQCon _ _ _ -> True
    TIntLit _ _ -> True
    TBigLit _ _ -> True
    TCharLit _ _ -> True
    TStrLit _ _ -> True
    TFloatLit _ _ -> True
    TPunc _ '(' -> True
    TPunc _ '[' -> True
    _ -> False)

-- | Atomic pattern (no operator chains at top level).
pAPat :: P HsPat
pAPat = do
  t <- peek
  case t of
    TVarSym _ "~" -> do
      s <- pSym "~"
      p <- pAPat
      pure (PTilde s p)
    TVarSym _ "!" -> do
      s <- pSym "!"
      p <- pAPat
      pure (PBang s p)
    TVarSym _ "-" -> do
      s <- pSym "-"
      t2 <- peek
      case t2 of
        TIntLit _ i -> advance >> pure (PNegInt s i)
        _ -> pfail "expected negative literal in pattern"
    TId s "_" -> do
      _ <- advance
      pure (PWild s)
    TId s n -> do
      _ <- advance
      t2 <- peek
      case t2 of
        TVarSym _ "@" -> do
          _ <- pSym "@"
          p <- pAPat
          pure (PAs s n p)
        _ -> pure (PVar s n)
    TQId s m n -> do
      _ <- advance
      pure (PVar s (m ++ "." ++ n))
    TCon s n -> advance >> pConstructorPat s [n] False
    TQCon s m n -> advance >> pConstructorPat s [m,n] False
    TIntLit s i -> advance >> pure (PIntLit s i)
    TCharLit s c -> advance >> pure (PCharLit s c)
    TStrLit s v -> advance >> pure (PStrLit s v)
    TPunc s '(' -> pParenPat
    TPunc s '[' -> do
      _ <- pPunc '['
      ps <- pManyC (pPunc ',') pPat
      _ <- pPunc ']'
      pure (PList s ps)
    _ -> pfail "expected pattern"

pParenPat :: P HsPat
pParenPat = do
  s <- pPunc '('
  b <- pIsPunc ')'
  if b
  then do
    _ <- pPunc ')'
    pure (PTuple s [])
  else do
    p <- pPat
    isC <- pIsPunc ','
    if isC
    then do
      _ <- pPunc ','
      ps <- pSomeC (pPunc ',') pPat
      _ <- pPunc ')'
      pure (PTuple s (p : ps))
    else do
      _ <- pPunc ')'
      pure p

-- A constructor can take arguments at the head of a pattern, but each
-- argument is atomic. In `Task _ High done`, High and done are siblings.
-- Parentheses start a fresh full pattern, as in `Task _ (Level n) done`.
pPatOperand :: P HsPat
pPatOperand = do
  t <- peek
  case t of
    TCon _ _ -> applied
    TQCon _ _ _ -> applied
    _ -> pAPat
  where
    applied = do
      (sp, name) <- pQCon
      pConstructorPat sp name True

pConstructorPat :: Span -> QName -> Bool -> P HsPat
pConstructorPat sp name applied = do
  record <- pIsPunc '{'
  if record then do
    (fields,wild) <- pFields pPat PVar
    pure (PRecord sp name fields wild)
  else do
    args <- if applied then pManyA atAtomStart pAPat else pure []
    pure (PCon sp name args)

pFields :: P a -> (Span -> String -> a) -> P ([(String,a)],Bool)
pFields item pun = pBraces (fields [])
  where
    fields acc = do
      t <- peek
      case t of
        TPunc _ '}' -> pure (reverse acc,False)
        TDotDot _ -> advance >> pure (reverse acc,True)
        _ -> do
          (s,q) <- pQVar
          let n = case q of
                [m,v] -> m ++ "." ++ v
                _ -> last q
          explicit <- pIsSym "="
          x <- if explicit then advance >> item else pure (pun s (last q))
          more <- pIsPunc ','
          let acc' = (n,x):acc
          if more then advance >> fields acc' else pure (reverse acc',False)

-- | Full pattern including operator chains.
pPat :: P HsPat
pPat = do
  a <- pPatOperand
  t <- peek
  if isChainOp t
  then do
    ops <- collectPOps
    pure (PInfixChain (patSpan a) a ops)
  else pure a
  where
    collectPOps :: P [(Span, QName, HsPat)]
    collectPOps = do
      t <- peek
      if isChainOp t
      then do
        sp <- do
          t2 <- advance
          pure (tokSpan t2)
        op <- case t of
          TVarSym _ s -> pure [s]
          TConSym _ s -> pure [s]
          TPunc _ '`' -> do
            (_, n) <- pId
            _ <- pPunc '`'
            pure [n]
          _ -> pfail "expected operator"
        rhs <- pPatOperand
        rest <- collectPOps
        pure ((sp, op, rhs) : rest)
      else pure []

-- Types ------------------------------------------------------------------

pType :: P HsType
pType = do
  t <- pBType
  isA <- pIsArrow
  if isA
  then do
    _ <- pArrow
    t2 <- pType
    pure (HTFun (typeSpan t) t t2)
  else pure t

-- | Type atoms applied left-assoc (no arrows at top).
pBType :: P HsType
pBType = do
  ts <- pSomeA atTypeAtomStart pTypeAtom
  pure (foldl1 app ts)
  where
    app a b = HTApp (typeSpan a) a b

atTypeAtomStart :: P Bool
atTypeAtomStart = do
  t <- peek
  pure (case t of
    TId _ _ -> True
    TQId _ _ _ -> True
    TCon _ _ -> True
    TQCon _ _ _ -> True
    TPunc _ '(' -> True
    TPunc _ '[' -> True
    _ -> False)

pTypeAtom :: P HsType
pTypeAtom = do
  t <- peek
  case t of
    TVarSym s "!" -> advance >> fmap (HTStrict s) pTypeAtom
    TId s n -> advance >> pure (HTVar s n)
    TQId s m n -> advance >> pure (HTVar s (m ++ "." ++ n))
    TCon s n -> advance >> pure (HTCon s n)
    TQCon s m n -> advance >> pure (HTCon s (m ++ "." ++ n))
    TPunc s '(' -> pParenType
    TPunc s '[' -> do
      _ <- pPunc '['
      ty <- pType
      _ <- pPunc ']'
      pure (HTList s ty)
    _ -> pfail "expected type"

pParenType :: P HsType
pParenType = do
  s <- pPunc '('
  b <- pIsPunc ')'
  if b
  then do
    _ <- pPunc ')'
    pure (HTTuple s [])
  else do
    t1 <- pType
    isC <- pIsPunc ','
    if isC
    then do
      _ <- pPunc ','
      ts <- pSomeC (pPunc ',') pType
      _ <- pPunc ')'
      pure (HTTuple s (t1 : ts))
    else do
      _ <- pPunc ')'
      pure t1

typeSpan :: HsType -> Span
typeSpan t = case t of
  HTStrict s _ -> s
  HTVar s _ -> s
  HTCon s _ -> s
  HTApp s _ _ -> s
  HTFun s _ _ -> s
  HTTuple s _ -> s
  HTList s _ -> s

-- Expressions ------------------------------------------------------------

-- | Operator in expression chains.
pExpOp :: P (Span, QName)
pExpOp = do
  t <- peek
  if isExpressionOp t
  then do
    sp <- do
      t2 <- advance
      pure (tokSpan t2)
    n <- case t of
      TVarSym _ s -> pure [s]
      TConSym _ s -> pure [s]
      TPunc _ '`' -> do
        (_, n) <- pQName
        _ <- pPunc '`'
        pure n
      _ -> pfail "expected operator"
    pure (sp, n)
  else pfail "expected operator"

pExpr :: P HsExpr
pExpr = do
  first <- peek
  e <- pExp10
  t <- peek
  e2 <- if isExpressionOp t
    then do
      ops <- collectOps
      -- A leading minus belongs to this chain; a parenthesized (-x) is
      -- already a complete operand. Delay binding it until fixities are known.
      case (first,e) of
        (TVarSym s "-",HsNegApp _ x) -> pure (HsOpChain s x ((s,["\0minus"],x):ops))
        _ -> pure (HsOpChain (exprSpan e) e ops)
    else pure e
  isT <- pIsColon2
  if isT
  then do
    t3 <- peek
    _ <- advance
    ty <- pType
    pure (HsExprType (exprSpan e2) e2 ty)
  else pure e2
  where
    collectOps :: P [(Span, QName, HsExpr)]
    collectOps = do
      t <- peek
      sectionEnd <- inspect trailing
      if isExpressionOp t && not sectionEnd
      then do
        (sp, op) <- pExpOp
        rhs <- pExp10
        rest <- collectOps
        pure ((sp, op, rhs) : rest)
      else pure []
    trailing (TPunc _ '`':_:TPunc _ '`':TPunc _ ')':_) = True
    trailing (_:TPunc _ ')':_) = True
    trailing _ = False

-- | Expression at lambda/let/if/case/do/application level.
pExp10 :: P HsExpr
pExp10 = do
  t <- peek
  case t of
    TVarSym _ "\\" -> pLambda
    TKw _ "let" -> pLet
    TKw _ "if" -> pIf
    TKw _ "case" -> pCase
    TKw _ "do" -> pDo
    TQId s qualifier "do" -> do
      _ <- advance
      stmts <- pBraces (pManyB atStmtEnd pStmt)
      qualifiedBlock s qualifier stmts
    TVarSym _ "-" -> do
      s <- pSym "-"
      e <- pExp10
      pure (HsNegApp s e)
    _ -> pApp

pLambda :: P HsExpr
pLambda = do
  s <- pSym "\\"
  byCase <- pIsKw "case"
  if byCase then do
    _ <- advance
    alts <- pBraces (pManyB atAltEnd pAlt)
    let arg = "\0lambdaCase"
    pure (HsLambda s [PVar s arg] (HsCase s (HsVar s [arg]) alts))
  else do
    pats <- pSomeA atArrow pAPat
    _ <- pArrow
    e <- pExpr
    pure (HsLambda s pats e)
  where
    atArrow = do
      t <- peek
      pure (case t of
        TArrow _ -> False
        _ -> True)

pLet :: P HsExpr
pLet = do
  s <- pKw "let"
  ds <- pBraces pDecls
  _ <- pKw "in"
  e <- pExpr
  pure (HsLet s ds e)

pIf :: P HsExpr
pIf = do
  s <- pKw "if"
  multi <- pIsSym "|"
  if multi then do
    guards <- pSomeA (pIsSym "|") (pGuardPair pArrow)
    pure (HsCase s (HsTuple s []) [HsAlt s (PWild s) (guardedRhs s guards []) []])
  else do
    c <- pExpr
    _ <- pKw "then"
    a <- pExpr
    _ <- pKw "else"
    b <- pExpr
    pure (HsIf s c a b)

atAltEnd :: P Bool
atAltEnd = do
  t <- peek
  pure (case t of
    TVRCurly _ -> True
    TPunc _ '}' -> True
    TEof _ -> True
    _ -> False)

pCase :: P HsExpr
pCase = do
  s <- pKw "case"
  e <- pExpr
  _ <- pKw "of"
  alts <- pBraces (pManyB atAltEnd pAlt)
  pure (HsCase s e alts)

pAlt :: P HsAlt
pAlt = do
  p <- pPat
  rhs <- pRhsWith pArrow
  pure (HsAlt (patSpan p) p rhs [])

atStmtEnd :: P Bool
atStmtEnd = atAltEnd

pDo :: P HsExpr
pDo = do
  s <- pKw "do"
  stmts <- pBraces (pManyB atStmtEnd pStmt)
  case stmts of
    [] -> pfail "empty do block"
    _ -> pure ()
  case last stmts of
    HsExprStmt _ _ -> pure ()
    _ -> pfail "do block must end in an expression"
  pure (HsDo s stmts)

-- Explicit dictionary-free do notation for the single-module bootstrap
-- subset. Q.do refers to ordinary in-scope functions bindQ and thenQ.
qualifiedBlock :: Span -> String -> [HsStmt] -> P HsExpr
qualifiedBlock sp q stmts = case stmts of
  [] -> pfail "do block must end in an expression"
  [HsExprStmt _ e] -> pure e
  st : rest -> do
    body <- qualifiedBlock sp q rest
    case st of
      HsLetStmt s ds -> pure (HsLet s ds body)
      HsExprStmt s e -> pure (call s "then" e body)
      HsGenStmt s pat e -> pure (call s "bind" e (HsLambda s [pat] body))
  where
    call s op x y = HsApp s (HsApp s (HsVar s [op ++ q]) x) y

pStmt :: P HsStmt
pStmt = palts
  [ do
    p <- pPat
    _ <- pLArrow
    e <- pExpr
    pure (HsGenStmt (patSpan p) p e)
  , do
    s <- pKw "let"
    ds <- pBraces pDecls
    pure (HsLetStmt s ds)
  , do
    e <- pExpr
    pure (HsExprStmt (exprSpan e) e) ]

-- | Application-level expression.
pApp :: P HsExpr
pApp = do
  a <- pAExpr
  args <- pManyA atAppEnd pAExpr
  t <- peek
  let applied = foldl appSp a args
  case t of
    TKw _ k | k `elem` ["do","if","case","let"] -> fmap (appSp applied) pExp10
    TVarSym _ "\\" -> fmap (appSp applied) pLambda
    _ -> pure applied
  where
    appSp f a = HsApp (exprSpan f) f a
    atAppEnd = atAtomStart

pAExpr :: P HsExpr
pAExpr = do
  e <- pSimpleExpr
  updates e
  where
    updates e = do
      record <- pIsPunc '{'
      if not record then pure e else do
        (fields,wild) <- pFields pExpr (\s n -> HsVar s [n])
        updates (HsRecord (exprSpan e) e fields wild)

pSimpleExpr :: P HsExpr
pSimpleExpr = do
  t <- peek
  case t of
    TIntLit s i -> advance >> pure (HsIntLit s i)
    TBigLit s digits -> advance >> pure (HsApp s (HsVar s ["\0io:bigLiteral"]) (HsStrLit s digits))
    TCharLit s c -> advance >> pure (HsCharLit s c)
    TStrLit s v -> advance >> pure (HsStrLit s v)
    TFloatLit s d -> advance >> pure (HsFloatLit s d)
    TId s n -> do
      _ <- advance
      pure (HsVar s [n])
    TQId s m n -> advance >> pure (HsVar s [m, n])
    TCon s n -> advance >> pure (HsCon s [n])
    TQCon s m n -> advance >> pure (HsCon s [m, n])
    TPunc s '(' -> pParenExpr
    TPunc s '[' -> pBracketExpr
    TVRCurly _ -> pfail "expected an expression before the end of the block"
    TVSemi _ -> pfail "expected an expression before the next declaration"
    TEof _ -> pfail "expected an expression at the end of the file"
    _ -> pfail ("unexpected token: " ++ showToken t)

pParenExpr :: P HsExpr
pParenExpr = do
  s <- pPunc '('
  b <- pIsPunc ')'
  tuple <- pIsPunc ','
  if tuple then do
    commas <- pSomeA (pIsPunc ',') (pPunc ',')
    _ <- pPunc ')'
    let names = ["\0tuple" ++ show i | i <- [1..length commas + 1]]
    pure (HsLambda s (map (PVar s) names) (HsTuple s [HsVar s [n] | n <- names]))
  else if b
  then do
    _ <- pPunc ')'
    pure (HsTuple s [])
  else do
    -- section starting with operator: (op e) or (op)
    t <- peek
    secR <- palts
      [ do
        (sp, op) <- pExpOp
        _ <- pPunc ')'
        pure (Just (HsVar sp op))
      , do
        (sp, op) <- pExpOp
        -- (-e) is prefix negation, not a right section. Let pExpr parse
        -- the entire chain so (-7 + 2) doesn't turn into -(7 + 2).
        if op == ["-"] then pfail "prefix minus" else pure ()
        e <- pExpr
        _ <- pPunc ')'
        pure (Just (HsSectionR sp op e))
      , pure Nothing ]
    case secR of
      Just r -> pure r
      Nothing -> do
        e <- pExpr
        isC <- pIsPunc ','
        if isC
        then do
          _ <- pPunc ','
          es <- pSomeC (pPunc ',') pExpr
          _ <- pPunc ')'
          pure (HsTuple s (e : es))
        else do
          t2 <- peek
          if isExpressionOp t2
          then do
            (sp, op) <- pExpOp
            _ <- pPunc ')'
            pure (HsSectionL sp e op)
          else do
            _ <- pPunc ')'
            pure e

pBracketExpr :: P HsExpr
pBracketExpr = do
  s <- pPunc '['
  b <- pIsPunc ']'
  if b
  then do
    _ <- pPunc ']'
    pure (HsList s [])
  else do
    e1 <- pExpr
    isC <- pIsPunc ','
    if isC
    then do
      _ <- pPunc ','
      es <- pSomeC (pPunc ',') pExpr
      t <- peek
      case t of
        TDotDot _ -> do
          _ <- pSym ".."
          afterDD s (Just e1) (Just (last es))
        _ -> do
          _ <- pPunc ']'
          pure (HsList s (e1 : es))
    else do
      isDD <- pIsSym ".."
      if isDD
      then do
        _ <- pSym ".."
        afterDD s (Just e1) Nothing
      else do
        isBar <- pIsSym "|"
        if isBar
        then do
          _ <- pSym "|"
          qs <- pSomeC (pPunc ',') pStmt
          _ <- pPunc ']'
          pure (HsListComp s e1 qs)
        else do
          _ <- pPunc ']'
          pure (HsList s [e1])
  where
    atEndBracket = do
      t <- peek
      pure (case t of
        TPunc _ ']' -> True
        _ -> False)
    -- [e .. ] [e .. c] [e, t .. ] [e, t .. c]
    afterDD s mfrom mthen = do
      isR <- atEndBracket
      if isR
      then do
        _ <- pPunc ']'
        pure (HsEnum s mfrom mthen Nothing)
      else do
        e2 <- pExpr
        _ <- pPunc ']'
        pure (HsEnum s mfrom mthen (Just e2))

exprSpan :: HsExpr -> Span
exprSpan e = case e of
  HsVar s _ -> s
  HsCon s _ -> s
  HsIntLit s _ -> s
  HsCharLit s _ -> s
  HsStrLit s _ -> s
  HsFloatLit s _ -> s
  HsApp s _ _ -> s
  HsRecord s _ _ _ -> s
  HsInfixApp s _ _ _ -> s
  HsOpChain s _ _ -> s
  HsNegApp s _ -> s
  HsLambda s _ _ -> s
  HsLet s _ _ -> s
  HsIf s _ _ _ -> s
  HsCase s _ _ -> s
  HsDo s _ -> s
  HsTuple s _ -> s
  HsList s _ -> s
  HsEnum s _ _ _ -> s
  HsListComp s _ _ -> s
  HsSectionL s _ _ -> s
  HsSectionR s _ _ -> s
  HsExprType s _ _ -> s
