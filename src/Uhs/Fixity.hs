-- Fixity resolution: rewrite flat operator chains into trees.

module Uhs.Fixity where

import Uhs.SrcLoc
import Uhs.Ast

-- (precedence, associativity: 'l', 'r', 'n')
type Fixities = [(String, (Int, Char))]
data FixTable = FixTable Fixities [(String,String)] [RecordShape] (Span -> String -> HsExpr) Bool
data RecordShape = RecordShape Span String String [String]
                 | UpdateShape String String String [String] [String]
                   -- qualification, defining type, constructor, all fields, visible fields

defaultFixities :: Fixities
defaultFixities =
  [ ("$", (0, 'r')), ("$!", (0, 'r')), ("seq", (0, 'r')), ("&", (1, 'l'))
  , (">>=", (1, 'l')), (">>", (1, 'l'))
  , ("||", (2, 'r')), ("&&", (3, 'r')), ("<|>", (3, 'l'))
  , ("==", (4, 'n')), ("/=", (4, 'n')), ("<", (4, 'n')), ("<=", (4, 'n'))
  , (">", (4, 'n')), (">=", (4, 'n')), ("<*>", (4, 'l')), ("<$>", (4, 'l'))
  , ("++", (5, 'r')), (":", (5, 'r')), ("<>", (6, 'r'))
  , ("+", (6, 'l')), ("-", (6, 'l'))
  , ("*", (7, 'l')), ("/", (7, 'l')), ("%", (7, 'l'))
  , ("div", (7, 'l')), ("mod", (7, 'l')), ("quot", (7, 'l')), ("rem", (7, 'l'))
  , ("^", (8, 'r')), ("^^", (8, 'r')), ("**", (8, 'r'))
  , (".", (9, 'r')), ("!!", (9, 'l')), (">>>", (9, 'l'))
  ]

fixOf :: FixTable -> QName -> (Int, Char)
fixOf (FixTable tbl _ _ _ _) op =
  let n = last op
  in case lookup n tbl of
    Just v -> v
    Nothing -> case lookup n defaultFixities of
      Just v -> v
      Nothing -> (9, 'l')

precOf :: FixTable -> QName -> Int
precOf tbl op = fst (fixOf tbl op)

collectFixities :: [HsDecl] -> Fixities
collectFixities = concatMap go
  where
    go d = case d of
      HsInfixDecl _ kw prec ns -> map (\n -> (n, (prec, assocOf kw))) ns
      HsClassDecl _ _ _ _ ds -> collectFixities ds
      HsInstDecl _ _ _ ds -> collectFixities ds
      _ -> []
    assocOf kw = case kw of
      "infixl" -> 'l'
      "infixr" -> 'r'
      _ -> 'n'

-- | Resolve all operator chains in a module's declarations.
resolveFixities :: [HsDecl] -> Either String [HsDecl]
resolveFixities = resolveIn False [] [] []

resolveIn :: Bool -> [(String,String)] -> [RecordShape] -> Fixities -> [HsDecl] -> Either String [HsDecl]
resolveIn lower names imported precedence ds = do
  let local = concatMap recordShapes ds
      positional = [RecordShape s t c (positionalLabels ts) | HsDataDecl _ _ t _ cs _ <- ds,HsConDecl s c ts <- cs] ++
                   [RecordShape s t c (positionalLabels ts) | HsNewtypeDecl _ _ t _ (HsConDecl s c ts) _ <- ds]
      tbl = FixTable (collectFixities ds ++ precedence) names (local ++ imported ++ positional) (\s n -> HsVar s [n]) lower
  mapM_ checkShape local
  mapM (fixDecl tbl) (ds ++ concatMap selectors local)

recordShapes :: HsDecl -> [RecordShape]
recordShapes (HsDataDecl _ _ ty _ cs _) = [RecordShape sp ty c (map fst fs) | HsRecConDecl sp c fs <- cs]
recordShapes (HsNewtypeDecl _ _ ty _ (HsRecConDecl sp c fs) _) = [RecordShape sp ty c (map fst fs)]
recordShapes _ = []

-- C{} is a constructor test even for a non-record constructor. Keep the
-- arity available for patterns without generating any field selectors.
positionalLabels :: [HsType] -> [String]
positionalLabels ts = map (const "\0slot") ts

checkShape :: RecordShape -> Either String ()
checkShape (RecordShape sp _ _ names) = distinctFields sp names
checkShape (UpdateShape _ _ _ _ _) = Right ()

distinctFields :: Span -> [String] -> Either String ()
distinctFields _ [] = Right ()
distinctFields sp (n:ns) = if n `elem` ns then Left (show sp ++ ": duplicate record field '" ++ n ++ "'")
  else distinctFields sp ns

-- Ordinary equations give selectors the same HM generalization, sharing,
-- exhaustiveness and higher-order behavior as a hand-written function.
selectors :: RecordShape -> [HsDecl]
selectors (RecordShape sp _ con fields) = map selector fields
  where
    selector n =
      let key = "\0field"
          pats = [if f == n then PVar sp key else PWild sp | f <- fields]
          rhs = HsUnRhs (HsVar sp [key]) []
      in HsFunBind sp [HsMatch sp n [PCon sp [con] pats] rhs]
selectors (UpdateShape _ _ _ _ _) = []

scopedName :: FixTable -> Char -> String -> String
scopedName (FixTable _ names _ _ _) space n = maybe n id (lookup (space:n) names)

scopedCon :: FixTable -> QName -> QName
scopedCon tbl [n] = [scopedName tbl 'c' n]
scopedCon tbl [m,n] = [scopedName tbl 'c' (m ++ "." ++ n)]
scopedCon _ ns = ns

-- Backtick syntax also admits data constructors. Leave variable names
-- (including qualified variables) to the lexical renamer.
scopedOp :: FixTable -> QName -> QName
scopedOp tbl q = case last q of
  c:_ | c == ':' || (c >= 'A' && c <= 'Z') -> scopedCon tbl q
  _ -> q

fixDecl :: FixTable -> HsDecl -> Either String HsDecl
fixDecl tbl d = case d of
  HsTypeSig s ns ctx ty -> do
    ty' <- fixType tbl ty
    pure (HsTypeSig s ns ctx ty')
  HsTypeDecl s n tvs ty -> do
    ty' <- fixType tbl ty
    pure (HsTypeDecl s (scopedName tbl 't' n) tvs ty')
  HsDataDecl s ctx n tvs cons deriv -> do
    cons' <- mapM (fixConDecl tbl) cons
    deriv' <- mapM (fixType tbl) deriv
    pure (HsDataDecl s ctx (scopedName tbl 't' n) tvs cons' deriv')
  HsNewtypeDecl s ctx n tvs c deriv -> do
    c' <- fixConDecl tbl c
    deriv' <- mapM (fixType tbl) deriv
    pure (HsNewtypeDecl s ctx (scopedName tbl 't' n) tvs c' deriv')
  HsFunBind s ms -> do
    ms' <- mapM (fixMatch tbl) ms
    pure (HsFunBind s ms')
  HsPatBind s p rhs -> do
    p' <- fixPat tbl p
    rhs' <- fixRhs tbl rhs
    pure (HsPatBind s p' rhs')
  HsClassDecl s ctx n tvs ds -> do
    ds' <- mapM (fixDecl tbl) ds
    pure (HsClassDecl s ctx n tvs ds')
  HsInstDecl s ctx ty ds -> do
    ty' <- fixType tbl ty
    ds' <- mapM (fixDecl tbl) ds
    pure (HsInstDecl s ctx ty' ds')
  HsDerivingDecl s ctx ty -> do
    ty' <- fixType tbl ty
    pure (HsDerivingDecl s ctx ty')
  HsForeignImport s c symbol n ty -> do
    ty' <- fixType tbl ty
    pure (HsForeignImport s c symbol n ty')
  HsForeignExport s c n ty -> do
    ty' <- fixType tbl ty
    pure (HsForeignExport s c n ty')
  HsDefaultDecl s tys -> do
    tys' <- mapM (fixType tbl) tys
    pure (HsDefaultDecl s tys')
  d -> pure d

fixConDecl :: FixTable -> HsConDecl -> Either String HsConDecl
fixConDecl tbl c = case c of
  HsConDecl s n tys -> do
    tys' <- mapM (fixType tbl) tys
    pure (HsConDecl s (scopedName tbl 'c' n) tys')
  HsRecConDecl s n fields -> do
    tys <- mapM (fixType tbl . snd) fields
    pure (HsConDecl s (scopedName tbl 'c' n) tys)

-- The renamer gives every function a unique ID, shared by its equations.
-- The same dictionary binder is needed in each clause, even when inference
-- shares a single receiver variable across all clauses.
dictArg :: String -> String
dictArg key = "\0dictionary:" ++ dropWhile (/= '\0') (drop 3 key)

fixMatch :: FixTable -> HsMatch -> Either String HsMatch
fixMatch tbl (HsMatch s n pats rhs) = do
  pats' <- mapM (fixPat tbl) pats
  rhs' <- fixRhs tbl rhs
  let args = if take 3 n == "\0q:" then PVar s (dictArg n):pats' else pats'
  pure (HsMatch s n args rhs')

fixRhs :: FixTable -> HsRhs -> Either String HsRhs
fixRhs tbl r = case r of
  HsTrialRhs s e ws -> do
    e' <- fixExpr tbl e
    ws' <- mapM (fixDecl tbl) ws
    pure (HsTrialRhs s e' ws')
  HsUnRhs e ws -> do
    e' <- fixExpr tbl e
    ws' <- mapM (fixDecl tbl) ws
    pure (HsUnRhs e' ws')
  HsGuardRhs s gs ws -> do
    gs' <- mapM (\(gsp, g, e) -> do
      g' <- fixExpr tbl g
      e' <- fixExpr tbl e
      pure (gsp, g', e')) gs
    ws' <- mapM (fixDecl tbl) ws
    pure (HsGuardRhs s gs' ws')

fixAlt :: FixTable -> HsAlt -> Either String HsAlt
fixAlt tbl (HsAlt s p rhs ws) = do
  p' <- fixPat tbl p
  rhs' <- fixRhs tbl rhs
  ws' <- mapM (fixDecl tbl) ws
  pure (HsAlt s p' rhs' ws')

fixStmt :: FixTable -> HsStmt -> Either String HsStmt
fixStmt tbl st = case st of
  HsGenStmt s p e -> do
    p' <- fixPat tbl p
    e' <- fixExpr tbl e
    pure (HsGenStmt s p' e')
  HsLetStmt s ds -> do
    ds' <- mapM (fixDecl tbl) ds
    pure (HsLetStmt s ds')
  HsExprStmt s e -> do
    e' <- fixExpr tbl e
    pure (HsExprStmt s e')

fixType :: FixTable -> HsType -> Either String HsType
fixType tbl t = case t of
  HTStrict sp ty -> fmap (HTStrict sp) (fixType tbl ty)
  HTCon s n -> pure (HTCon s (scopedName tbl 't' n))
  HTApp s a b -> do
    a' <- fixType tbl a
    b' <- fixType tbl b
    pure (HTApp s a' b')
  HTFun s a b -> do
    a' <- fixType tbl a
    b' <- fixType tbl b
    pure (HTFun s a' b')
  HTTuple s ts -> do
    ts' <- mapM (fixType tbl) ts
    pure (HTTuple s ts')
  HTList s t2 -> do
    t2' <- fixType tbl t2
    pure (HTList s t2')
  _ -> pure t

fixPat :: FixTable -> HsPat -> Either String HsPat
fixPat tbl p = case p of
  PRecord sp name fields wild -> do
    labels <- fieldsFor tbl sp name (map fst fields)
    let value f = maybe (if wild then PVar sp f else PWild sp) id (lookup f (unqualFields fields))
    fixPat tbl (PCon sp name (map value labels))
  PCon s n args -> do
    args' <- mapM (fixPat tbl) args
    pure (PCon s (scopedCon tbl n) args')
  PInfix s l n r -> do
    l' <- fixPat tbl l
    r' <- fixPat tbl r
    pure (PInfix s l' n r')
  PInfixChain s a0 ops -> do
    a0' <- fixPat tbl a0
    ops' <- mapM (\(sp, op, r) -> do
      r' <- fixPat tbl r
      pure (sp, op, r')) ops
    resolvePatChain tbl a0' ops'
  PTuple s ps -> do
    ps' <- mapM (fixPat tbl) ps
    pure (PTuple s ps')
  PList s ps -> do
    ps' <- mapM (fixPat tbl) ps
    pure (PList s ps')
  PAs s n p2 -> do
    p2' <- fixPat tbl p2
    pure (PAs s n p2')
  PTilde s p2 -> do
    p2' <- fixPat tbl p2
    pure (PTilde s p2')
  PBang s p2 -> do
    p2' <- fixPat tbl p2
    pure (PBang s p2')
  _ -> pure p

-- | Precedence climbing over an expression operator chain.
climbE :: FixTable -> Int -> HsExpr -> [(Span, QName, HsExpr)]
       -> Either String (HsExpr, [(Span, QName, HsExpr)])
climbE tbl minP left rest = case rest of
  [] -> Right (left, [])
  (sp, op, r) : more ->
    let (prec, assoc) = fixOf tbl op
    in if prec < minP
       then Right (left, rest)
       else case assoc of
         'l' -> case climbE tbl (prec + 1) r more of
           Left e -> Left e
           Right (operand, more') ->
              climbE tbl minP (HsInfixApp sp left (scopedOp tbl op) operand) more'
         'r' -> case climbE tbl prec r more of
           Left e -> Left e
           Right (operand, more') ->
             climbE tbl minP (HsInfixApp sp left (scopedOp tbl op) operand) more'
         -- A non-associative operator still binds *less* tightly than
         -- higher-precedence operators on its right (x == y + 1).
         _ -> case climbE tbl (prec + 1) r more of
           Left e -> Left e
           Right (operand, more') -> case more' of
             (sp2, op2, _) : _ | precOf tbl op2 == prec -> nonAssoc sp2 op2
             _ -> climbE tbl minP (HsInfixApp sp left (scopedOp tbl op) operand) more'

nonAssoc :: Span -> QName -> Either String a
nonAssoc sp op = Left (show sp ++ ": non-associative operator '" ++ last op
  ++ "'\nhelp: use parentheses or combine separate comparisons with `&&`")

-- | Precedence climbing over a pattern operator chain.
climbP :: FixTable -> Int -> HsPat -> [(Span, QName, HsPat)]
       -> Either String (HsPat, [(Span, QName, HsPat)])
climbP tbl minP left rest = case rest of
  [] -> Right (left, [])
  (sp, op, r) : more ->
    let (prec, assoc) = fixOf tbl op
    in if prec < minP
       then Right (left, rest)
       else case assoc of
         'l' -> case climbP tbl (prec + 1) r more of
           Left e -> Left e
           Right (operand, more') ->
              climbP tbl minP (PInfix sp left op operand) more'
         'r' -> case climbP tbl prec r more of
           Left e -> Left e
           Right (operand, more') ->
             climbP tbl minP (PInfix sp left op operand) more'
         _ -> case climbP tbl (prec + 1) r more of
           Left e -> Left e
           Right (operand, more') -> case more' of
             (sp2, op2, _) : _ | precOf tbl op2 == prec -> nonAssoc sp2 op2
             _ -> climbP tbl minP (PInfix sp left op operand) more'

fieldBase :: String -> String
fieldBase n = reverse (takeWhile (/= '.') (reverse n))

fieldPrefix :: String -> String
fieldPrefix n = reverse (dropWhile (/= '.') (reverse n))

unqualFields :: [(String,a)] -> [(String,a)]
unqualFields fields = [(fieldBase n,x) | (n,x) <- fields]

fieldsFor :: FixTable -> Span -> QName -> [String] -> Either String [String]
fieldsFor (FixTable _ _ shapes _ _) sp name labels = do
  distinctFields sp (map fieldBase labels)
  case [fs | RecordShape _ _ n fs <- shapes, joinCon name == n] of
    [] -> Left (show sp ++ ": unknown record constructor '" ++ last name ++ "'")
    fs:_ -> case filter (\f -> not (fieldBase f `elem` fs) || not (fieldPrefix f `elem` ["",fieldPrefix (joinCon name)])) labels of
      [] -> Right fs
      bad:_ -> Left (show sp ++ ": unknown record field '" ++ bad ++ "' for " ++ last name)
  where
    joinCon [m,c] = m ++ "." ++ c
    joinCon ns = last ns

expandRecord :: FixTable -> Span -> HsExpr -> [(String,HsExpr)] -> Bool -> Either String HsExpr
expandRecord tbl sp (HsCon _ name) fields wild = do
  labels <- fieldsFor tbl sp name (map fst fields)
  let omitted f = if wild then HsVar sp [f] else HsVar sp ["\0missingField"]
      argument f = maybe (omitted f) id (lookup f (unqualFields fields))
  pure (foldl (HsApp sp) (HsCon sp name) (map argument labels))
expandRecord (FixTable _ _ shapes _ _) sp base fields wild = do
  let values = unqualFields fields
      names = map fst values
      prefixes = [p | (n,_) <- fields,p <- [fieldPrefix n],not (null p)]
      visible p = if null prefixes then null p else all (==p) prefixes
      choices = [(ty,c,fs) | RecordShape _ ty c fs <- shapes,visible (fieldPrefix c),all (\n -> n `elem` fs) names] ++
                [(ty,c,fs) | UpdateShape p ty c fs exposed <- shapes,visible p,all (\n -> n `elem` exposed) names]
      rebuild (_,c,fs) =
        let old f = "\0old:" ++ f
            pat = PCon sp [c] [PVar sp (old f) | f <- fs]
            arg f = maybe (HsVar sp [old f]) id (lookup f values)
            body = foldl (HsApp sp) (HsCon sp [c]) (map arg fs)
        in HsAlt sp pat (HsUnRhs body []) []
  distinctFields sp names
  if wild || null names then Left (show sp ++ ": a record update needs explicit fields")
  else case choices of
    [] -> Left (show sp ++ ": no record has all the specified fields: " ++ unwords names)
    (owner,_,_) : rest ->
      if any (\(ty,_,_) -> ty /= owner) rest
        then Left (show sp ++ ": ambiguous record update")
        else Right (HsCase sp base (map rebuild choices))

fixExpr :: FixTable -> HsExpr -> Either String HsExpr
fixExpr tbl@(FixTable _ _ _ resolve lower) e = case e of
  HsVar sp [n] -> pure (resolve sp n)
  HsIntLit sp n | n < 0 -> case resolve sp "magnitude" of
    HsVar _ ["magnitude"] -> pure e
    fn -> pure (HsApp sp fn (HsStrLit sp "9223372036854775808"))
  HsIntLit sp n -> case resolve sp "literal" of
    HsVar _ ["Double"] -> pure (HsFloatLit sp (show n ++ ".0"))
    HsVar _ ["Float"] -> pure (HsFloatLit sp (show n ++ ".0f"))
    HsVar _ [convert] | convert /= "literal" -> pure (HsApp sp (HsVar sp [convert]) e)
    fn@(HsApp _ _ _) -> pure (HsApp sp fn e)
    _ -> pure e
  HsFloatLit sp value -> case resolve sp "fraction" of
    HsVar _ ["Float"] -> pure (HsFloatLit sp (value ++ "f"))
    _ -> pure e
  HsCon s ["\0io:Handler"] -> pure (resolve s "\0io:Handler")
  HsCon s name -> pure (HsCon s (scopedCon tbl name))
  HsRecord sp base fields wild -> do
    expanded <- expandRecord tbl sp base fields wild
    fixExpr tbl expanded
  HsApp s a b -> do
    a' <- fixExpr tbl a
    b' <- fixExpr tbl b
    pure (HsApp s a' b')
  HsInfixApp s a n b -> do
    a' <- fixExpr tbl a
    b' <- fixExpr tbl b
    case n of
      [x] -> case resolve s x of
        HsVar _ op -> pure (HsInfixApp s a' op b')
        fn -> pure (HsApp s (HsApp s fn a') b')
      _ -> pure (HsInfixApp s a' n b')
  HsOpChain _ x ((sp,["\0minus"],_):ops) -> do
    -- Prefix '-' has precedence 6. It encloses powers, products and
    -- division but not an immediately following addition or subtraction.
    a <- fixExpr tbl x
    rest <- mapM (\(s,op,r) -> do
      r' <- fixExpr tbl r
      pure (s,op,r')) ops
    (arg,remaining) <- climbE tbl 7 a rest
    fmap fst (climbE tbl 0 (HsNegApp sp arg) remaining)
  HsOpChain s e0 ops -> do
    e0' <- fixExpr tbl e0
    ops' <- mapM (\(sp, op, r) -> do
      r' <- fixExpr tbl r
      pure (sp, op, r')) ops
    case climbE tbl 0 e0' ops' of
      Left err -> Left err
      Right (r, leftover) -> case leftover of
        [] -> pure r
        _ -> Left "unresolved operator chain"
  HsNegApp s a -> do
    a' <- fixExpr tbl a
    case resolve s "negate" of
      HsVar _ ["negate"] -> pure (HsNegApp s a')
      f -> pure (HsApp s f a')
  HsLambda s ps b -> do
    ps' <- mapM (fixPat tbl) ps
    b' <- fixExpr tbl b
    pure (HsLambda s ps' b')
  HsLet s ds b -> do
    ds' <- mapM (fixDecl tbl) ds
    b' <- fixExpr tbl b
    pure (HsLet s ds' b')
  HsIf s c a b -> do
    c' <- fixExpr tbl c
    a' <- fixExpr tbl a
    b' <- fixExpr tbl b
    pure (HsIf s c' a' b')
  HsCase s e alts -> do
    e' <- fixExpr tbl e
    alts' <- mapM (fixAlt tbl) alts
    pure (HsCase s e' alts')
  HsDo s stmts -> do
    stmts' <- mapM (fixStmt tbl) stmts
    pure (if lower then lowerBlock tbl s stmts' else HsDo s stmts')
  HsTuple s es -> do
    es' <- mapM (fixExpr tbl) es
    pure (HsTuple s es')
  HsList s es -> do
    es' <- mapM (fixExpr tbl) es
    pure (HsList s es')
  HsEnum s a b c -> do
    a' <- optFix a
    b' <- optFix b
    c' <- optFix c
    -- Keep arbitrary-precision ranges separate from the bounded Int/Char
    -- primitives, including when both endpoints currently fit in one word.
    case (resolve s "\0integerRange",a') of
      (HsVar _ ["\0integerRange"],_) -> pure (HsEnum s a' b' c')
      (fn,Just x) -> pure (foldl (HsApp s) fn [x,optional b',optional c'])
      _ -> Left (show s ++ ": enumeration has no starting value")
    where
      optFix = maybe (Right Nothing) (\x -> fmap Just (fixExpr tbl x))
      optional Nothing = HsCon s ["#Uhs.Base.Nothing"]
      optional (Just x) = HsApp s (HsCon s ["#Uhs.Base.Just"]) x
  HsListComp s e0 qs -> do
    e0' <- fixExpr tbl e0
    qs' <- mapM (fixStmt tbl) qs
    pure (HsListComp s e0' qs')
  HsSectionL s a op -> do
    a' <- fixExpr tbl a
    case scopedOp tbl op of
      [n] -> case resolve s n of
        HsVar _ name -> pure (HsSectionL s a' name)
        fn -> pure (HsApp s fn a')
      _ -> pure (HsSectionL s a' op)
  HsSectionR s op a -> do
    a' <- fixExpr tbl a
    case scopedOp tbl op of
      [n] -> case resolve s n of
        HsVar _ name -> pure (HsSectionR s name a')
        fn -> pure (HsApp s (HsApp s (HsVar s ["flip"]) fn) a')
      _ -> pure (HsSectionR s op a')
  HsExprType s a ty -> do
    a' <- fixExpr tbl a
    ty' <- fixType tbl ty
    pure (HsExprType s a' ty')
  e0 -> pure e0

-- Expose the bind sites to HM so do notation and explicit operators use
-- identical instance selection. The parser has checked the final statement.
lowerBlock :: FixTable -> Span -> [HsStmt] -> HsExpr
lowerBlock _ _ [HsExprStmt _ e] = e
lowerBlock tbl@(FixTable _ names _ _ _) sp (st:rest) =
  let body = lowerBlock tbl sp rest
      call s op a b = HsApp s (HsApp s (HsVar s [op]) a) b
      success s p = HsAlt s p (HsUnRhs body []) []
      failure s = HsAlt s (PWild s) (HsUnRhs (HsApp s (HsVar s ["fail"])
        (HsStrLit s ("Pattern match failure in do expression at " ++ show s ++ ""))) []) []
      simple (PVar _ _) = True
      simple (PWild _) = True
      simple (PTilde _ _) = True
      simple (PTuple _ ps) = all simple ps
      simple (PCon _ [n] ps) = ('u':n) `elem` map fst names && all simple ps
      simple (PBang _ p) = simple p
      simple (PAs _ _ p) = simple p
      simple _ = False
  in case st of
    HsLetStmt s ds -> HsLet s ds body
    HsExprStmt s e -> call s ">>" e body
    HsGenStmt s p e ->
      let k = if simple p then HsLambda s [p] body else
                HsLambda s [PVar s "\0match"] (HsCase s (HsVar s ["\0match"]) [success s p,failure s])
      in call s ">>=" e k
lowerBlock _ sp [] = HsDo sp []

-- | Resolve a resolved-pattern from chain: top must be infix op.
resolvePatChain :: FixTable -> HsPat -> [(Span, QName, HsPat)] -> Either String HsPat
resolvePatChain tbl a0 ops = case climbP tbl 0 a0 ops of
  Left err -> Left err
  Right (r, leftover) -> case leftover of
    [] -> pure r
    _ -> Left "unresolved operator chain in pattern"
