-- Core desugaring and closure conversion for the renamed, fixity-resolved AST.
--
-- All generated names start with NUL, which cannot occur in a source name.
-- The implementation deliberately uses association lists only so that it can
-- be compiled by MicroHs.

module Uhs.Core
  ( Literal(..), immediateInt, Expr(..), Bind(..), Clause(..), Right(..), Pattern(..)
  , ConInfo(..), CoreModule(..), desugarModule, liveProgram, liveLet, freeVarsExpr, lambdaSpine, Demand(..)
  , LModule(..), LClosure(..), LKind(..), LExpr(..), LBind(..), LClause(..)
  , LRight(..), IntTerm(..), IntBody(..), Entry(..), NativeType(..), foreignClosures, closureConvert, closureConvertWith
  ) where

import qualified Uhs.Ast as A
import Uhs.SrcLoc (Span)
import Uhs.Index
import Uhs.Pass

-- Core IR -------------------------------------------------------------------

data Literal = LInt Int | LChar Char | LDouble String | LString String

-- Two tag bits and a sign bit must fit even on a 32-bit target.
immediateInt :: Int -> Bool
immediateInt n = n >= -536870912 && n < 536870912

data Expr
  = Var String
  | Lit Literal
  | App Expr Expr
  | Lam String Expr
  | Let [Bind] Expr
  | Match [Expr] [Clause]
  | RunKernel [Expr] LExpr -- closed, demand-checked entry selected during extraction

data Bind = Bind String Expr

data Clause = Clause [Pattern] Right

data Right = Body Expr | Guards [(Expr, Expr)] | Trial Expr

data Pattern
  = PVar String
  | PWild
  | PCon String [Pattern]
  | PLit Literal
  | PAs String Pattern
  | PForce Pattern
  | PDelayed String Pattern

data ConInfo = ConInfo String Int Int [Int]
  -- constructor source/qualified name, globally unique tag, arity

data CoreModule = CoreModule [Bind] [ConInfo]

-- Check and desugar every definition, then optimize only those reachable
-- from the entry point. Renamed top-level IDs cannot be shadowed, so a
-- reference scan needs no local scope or repeated free-set unions. Retain
-- the complete constructor table: pattern-only tags must stay stable.
liveProgram :: String -> CoreModule -> CoreModule
liveProgram root (CoreModule binds constructors) =
  CoreModule (reachable [root] binds) constructors

-- Apply the same dependency closure to a recursive let after extraction.
-- Strict pattern bindings are reachable through makeLet's explicit seq.
-- Stop walking a body as soon as every binder is accounted for.
liveLet :: [Bind] -> Expr -> Expr
liveLet [b@(Bind n@('\0':_) _)] body = if n `elem` refs body [] then Let [b] body else body
liveLet bs body | any (\(Bind n _) -> take 1 n /= "\0") bs = Let bs body
liveLet bs body = case reachable (refs body []) bs of
  [] -> body
  kept -> Let kept body

reachable :: [String] -> [Bind] -> [Bind]
reachable roots binds = [b | (i,b) <- numbered,atId False i live]
  where
    numbered = zip [1..] binds
    defs = indexNames [(n,(i,e)) | (i,Bind n e) <- numbered]
    live = visit (length binds) Vacant roots
    visit 0 seen _ = seen
    visit _ seen [] = seen
    visit left seen (n:rest) = case findName n defs of
      Just (i,e) | not (atId False i seen) -> visit (left-1) (putId i True seen) (refs e rest)
      _ -> visit left seen rest

refs :: Expr -> [String] -> [String]
refs (Var n@('\0':_)) more = n:more
refs (App f x) more = refs f (refs x more)
refs (Lam _ body) more = refs body more
refs (Let bs body) more = foldr (\(Bind _ e) -> refs e) (refs body more) bs
refs (RunKernel args _) more = foldr refs more args
refs (Match xs rows) more = foldr refs (foldr clause more rows) xs
  where
    clause (Clause _ (Body e)) more = refs e more
    clause (Clause _ (Trial e)) more = refs e more
    clause (Clause _ (Guards gs)) more = foldr (\(g,e) rest -> refs g (refs e rest)) more gs
refs _ more = more

-- Lifted, closure-converted IR ----------------------------------------------

data LModule = LModule [LClosure] [String] [ConInfo]
  -- all closures, static top-level closure names, constructors

data LClosure = LClosure String LKind [String] [String] LExpr
  -- unique closure name, kind, captured vars, params, body

data LKind = LFun | LThunk

data Entry = Replace LExpr | Checked IntBody | Guarded Bool IntBody | Dynamic [(Int,Int)] IntBody

data LExpr
  = LVar String
  | LLit Literal
  | LApp LExpr LExpr
  | LRecur Int [LExpr] -- saturated tail jump; first argument slot follows captures
  | LDelay String [LExpr] -- simple arguments, evaluated or deferred by the RTS
  | LProject String String -- pair root and ordered field path
  | LDispatch [(String,String)] LExpr -- (producer thunk, fused entry), ordinary fallback
  | LMakeClosure String [String]
  | LLet [LBind] LExpr
  | LStrict String LExpr LExpr
  | LScalar [String] IntTerm -- demanded, straight-line integer expression
  | LMatch [LExpr] [LClause]
  | LWorker Bool IntBody (Maybe LExpr) -- Bool result flag, optional lazy fallback
  | LDynamic [(Int,Int)] IntBody LExpr -- slot/arity pairs and lazy fallback
  | LChecked IntBody LExpr
  | LKernel [(Int,Bool)] String -- zero-based argument slots in demand order, True for Double
  | LForeign String [NativeType] NativeType

data NativeType = NativeInt | NativeDouble | NativeString | NativeUnit

-- Scalar workers are closed, first-order Int programs. Slots are one-based;
-- the first slots are parameters. Only the entry/exit touches boxed values.
data IntTerm = KSlot Int | KLit Int | KBin String IntTerm IntTerm | KCall [IntTerm]
             | KDirect String [IntTerm]
             | KApply Int [IntTerm] -- checked closed scalar callback slot
             | KSelect String IntTerm IntTerm IntTerm IntTerm
data IntBody = KReturn IntTerm | KLet Int IntTerm IntBody
             | KIf String IntTerm IntTerm IntBody IntBody

data LBind = LBind String String LKind [String]
  -- binder var, closure name, kind, captured vars

data LClause = LClause [Pattern] LRight

data LRight = LBody LExpr | LGuards [(LExpr, LExpr)] | LTrial LExpr

-- Desugaring state ----------------------------------------------------------

type D a = Pass Int a

freshName :: String -> D String
freshName prefix = Pass (\n -> Right ('\0' : prefix ++ show n, n + 1))

freshNames :: String -> Int -> D [String]
freshNames _ 0 = pure []
freshNames prefix n = do
  name <- freshName prefix
  rest <- freshNames prefix (n - 1)
  pure (name : rest)

-- Module and declaration groups --------------------------------------------

-- | Desugar a renamed module whose operator chains have already been fixed.
desugarModule :: A.HsModule -> Either String CoreModule
desugarModule (A.HsModule _ _ _ _ decls) =
  case runPass (desugarDecls decls) 0 of
    Left err -> Left err
    Right (binds, _) -> Right (CoreModule binds (moduleConstructors decls))

data ValueDef
  = FunDef String [A.HsMatch]
  | PatDef Span A.HsPat A.HsRhs

-- The renamer has already checked duplicate binders. Group equations by
-- unique name in source order, sharing the same index strategy as HM.
collectValueDefs :: [A.HsDecl] -> Either String [ValueDef]
collectValueDefs ds = Right (map combine (groupNames key (concatMap raw ds)))
  where
    raw (A.HsFunBind _ ms) = [FunDef n [m] | m@(A.HsMatch _ n _ _) <- ms]
    raw (A.HsPatBind sp pat rhs) = [PatDef sp pat rhs]
    raw _ = []
    key (FunDef n _) = Just n
    key _ = Nothing
    combine group@(FunDef n _ : _) = FunDef n (concat [ms | FunDef _ ms <- group])
    combine group = head group

-- The final argument of an imported IO function is the world token. This
-- keeps a saturated source application lazy until the scheduler runs it.
foreignClosures :: [A.HsDecl] -> Either String [LClosure]
foreignClosures ds = mapM lower [d | d@(A.HsForeignImport _ _ _ _ _) <- ds]
  where
    lower (A.HsForeignImport sp conv symbol name ty)
      | conv /= "ccall" = Left (show sp ++ ": unsupported calling convention '" ++ conv ++ "'")
      | not (identifier symbol) = Left (show sp ++ ": expected a C identifier in foreign import")
      | otherwise = do
          (args,result) <- signature sp ty
          pure (LClosure name LFun [] (replicate (length args + 1) "") (LForeign symbol args result))
    lower _ = Left "internal error: expected foreign import"
    identifier [] = False
    identifier (c:cs) = letter c && all (\x -> letter x || (x >= '0' && x <= '9')) cs
    letter c = c == '_' || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    signature sp (A.HTFun _ arg rest) = do
      t <- native sp arg
      (ts,r) <- signature sp rest
      pure (t:ts,r)
    signature _ (A.HTApp _ (A.HTCon _ "IO") (A.HTTuple _ [])) = Right ([],NativeUnit)
    signature sp (A.HTApp _ (A.HTCon _ "IO") result) = do
      t <- native sp result
      pure ([],t)
    signature sp _ = Left (show sp ++ ": foreign imports must return an IO action")
    native _ (A.HTCon _ n) | n == "Int" || n == "CInt" = Right NativeInt
    native _ (A.HTCon _ n) | n == "Double" || n == "CDouble" = Right NativeDouble
    native _ (A.HTCon _ "CString") = Right NativeString
    native sp _ = Left (show sp ++ ": unsupported C type in foreign import")

desugarDecls :: [A.HsDecl] -> D [Bind]
desugarDecls decls = case collectValueDefs decls of
  Left err -> abort err
  Right defs -> fmap concat (mapM desugarDefinition defs)

-- A pattern binding has one shared RHS and lazy projections. A leading
-- bang additionally forces a match on entry to the local binding group.
projections :: String -> Pattern -> [Bind]
projections source pat = [Bind n (Match [Var source] [Clause [pat] (Body (Var n))])
                         | n <- patternBinders pat]

desugarDefinition :: ValueDef -> D [Bind]
desugarDefinition (PatDef _ (A.PVar _ name) rhs) = do
  right <- desugarRhs rhs
  pure [Bind name (rightExpression right)]
desugarDefinition (PatDef _ p rhs) = do
  source <- freshName "shared"
  right <- desugarRhs rhs
  pat <- desugarPattern p
  check <- case pat of
    PForce _ -> do
      strict <- freshName "strict"
      pure [Bind strict (Match [Var source] [Clause [pat] (Body (Var source))])]
    _ -> pure []
  pure (Bind source (rightExpression right) : check ++ projections source pat)
desugarDefinition (FunDef name matches) = do
  expr <- desugarMatches matches
  pure [Bind name expr]

desugarMatches :: [A.HsMatch] -> D Expr
desugarMatches [] = abort "function binding has no equations"
desugarMatches matches@(A.HsMatch _ _ pats _ : _) = do
  args <- freshNames "arg" (length pats)
  clauses <- mapM (desugarMatchClause (length pats)) matches
  let matched = Match (map Var args) clauses
  pure (foldr Lam matched args)

desugarMatchClause :: Int -> A.HsMatch -> D Clause
desugarMatchClause arity (A.HsMatch sp _ pats rhs) =
  if length pats /= arity
    then abort (show sp ++ ": equations for a function have different arities")
    else do
      pats' <- mapM desugarPattern pats
      right <- desugarRhs rhs
      pure (Clause pats' right)

rightExpression :: Right -> Expr
rightExpression (Body expr) = expr
rightExpression right = Match [] [Clause [] right]

desugarRhs :: A.HsRhs -> D Right
desugarRhs (A.HsTrialRhs _ expr decls) = do
  e <- desugarExpr expr
  bs <- desugarDecls decls
  pure (Trial (makeLet bs e))
desugarRhs (A.HsUnRhs expr whereDecls) = do
  expr' <- desugarExpr expr
  binds <- desugarDecls whereDecls
  pure (Body (makeLet binds expr'))
desugarRhs (A.HsGuardRhs _ guards whereDecls) = do
  binds <- desugarDecls whereDecls
  guards' <- mapM (desugarGuard binds) guards
  pure (Guards guards')

desugarGuard :: [Bind] -> (Span, A.HsExpr, A.HsExpr) -> D (Expr, Expr)
desugarGuard binds (_, guard, expr) = do
  guard' <- desugarExpr guard
  expr' <- desugarExpr expr
  pure (makeLet binds guard', makeLet binds expr')

addWhereDecls :: [A.HsDecl] -> Right -> D Right
addWhereDecls decls right = do
  binds <- desugarDecls decls
  pure (wrapRight binds right)

wrapRight :: [Bind] -> Right -> Right
wrapRight [] right = right
wrapRight binds (Body expr) = Body (makeLet binds expr)
wrapRight binds (Trial expr) = Trial (makeLet binds expr)
wrapRight binds (Guards guards) = Guards
  [(makeLet binds guard, makeLet binds expr) | (guard, expr) <- guards]

makeLet :: [Bind] -> Expr -> Expr
makeLet [] expr = expr
makeLet binds expr = Let binds (foldr demand expr binds)
  where
    demand (Bind n _) rest = if take 7 n == "\0strict" then App (App (Var "seq") (Var n)) rest else rest

-- Expressions ---------------------------------------------------------------

desugarExpr :: A.HsExpr -> D Expr
desugarExpr expr = case expr of
  A.HsVar _ ['\0':'%':kind:plan] -> do
    let render = App (Var "\0showAs") (Lit (LString plan))
        compose f = App (App (Var ".") (Var f)) render
    pure (if kind == 'p' then compose "putStrLn" else if kind == 's' then compose "++" else render)
  A.HsVar _ name -> pure (Var (joinQName name))
  A.HsCon _ name -> pure (Var (joinQName name))
  A.HsIntLit sp value -> do
    lit <- checkedInt sp value
    pure (Lit lit)
  A.HsCharLit _ value -> pure (Lit (LChar value))
  A.HsStrLit _ value -> pure (Lit (LString value))
  A.HsFloatLit _ value -> pure (Lit (LDouble value))
  A.HsApp _ fun arg -> do
    fun' <- desugarExpr fun
    arg' <- desugarExpr arg
    pure (App fun' arg')
  A.HsInfixApp _ left op right -> do
    left' <- desugarExpr left
    right' <- desugarExpr right
    pure (App (App (Var (joinQName op)) left') right')
  A.HsOpChain sp _ _ -> abort (show sp ++
    ": unresolved expression operator chain; run resolveFixities before desugarModule")
  A.HsNegApp _ value -> case value of
    A.HsIntLit _ intValue -> pure (Lit (negativeInt intValue))
    A.HsExprType _ (A.HsIntLit _ intValue) _ ->
      pure (Lit (negativeInt intValue))
    _ -> do
      value' <- desugarExpr value
      pure (App (Var "negate") value')
  A.HsLambda _ pats body -> do
    args <- freshNames "arg" (length pats)
    pats' <- mapM desugarPattern pats
    body' <- desugarExpr body
    let matched = Match (map Var args) [Clause pats' (Body body')]
    pure (foldr Lam matched args)
  A.HsLet _ decls body -> do
    binds <- desugarDecls decls
    body' <- desugarExpr body
    pure (makeLet binds body')
  A.HsIf _ cond yes no -> do
    cond' <- desugarExpr cond
    yes' <- desugarExpr yes
    no' <- desugarExpr no
    pure (Match [cond']
      [ Clause [PCon "True" []] (Body yes')
      , Clause [PCon "False" []] (Body no')
      ])
  A.HsCase _ scrut alts -> do
    scrut' <- desugarExpr scrut
    alts' <- mapM desugarAlt alts
    pure (Match [scrut'] alts')
  A.HsDo sp stmts -> desugarDo sp stmts
  A.HsTuple sp values -> do
    con <- tupleConstructor sp (length values)
    values' <- mapM desugarExpr values
    pure (foldl App (Var con) values')
  A.HsList _ values -> do
    values' <- mapM desugarExpr values
    pure (listExpression values')
  A.HsEnum sp from thenExpr to -> desugarEnum sp from thenExpr to
  A.HsListComp _ body quals -> desugarListComp body quals
  A.HsSectionL _ left op -> do
    arg <- freshName "section"
    left' <- desugarExpr left
    pure (Lam arg (App (App (Var (joinQName op)) left') (Var arg)))
  A.HsSectionR _ op right -> do
    arg <- freshName "section"
    right' <- desugarExpr right
    pure (Lam arg (App (App (Var (joinQName op)) (Var arg)) right'))
  A.HsExprType _ value _ -> desugarExpr value

checkedInt :: Span -> Int -> D Literal
checkedInt sp value
  | value < 0 = abort (show sp ++ ": integer literal outside the 64-bit Int range")
  | otherwise = pure (LInt value)

negativeInt :: Int -> Literal
negativeInt value = LInt (if value < 0 then value else negate value)

desugarAlt :: A.HsAlt -> D Clause
desugarAlt (A.HsAlt _ pat rhs whereDecls) = do
  pat' <- desugarPattern pat
  right <- desugarRhs rhs
  right' <- addWhereDecls whereDecls right
  pure (Clause [pat'] right')

desugarDo :: Span -> [A.HsStmt] -> D Expr
desugarDo sp [] = abort (show sp ++ ": empty do block")
desugarDo _ [A.HsExprStmt _ expr] = desugarExpr expr
desugarDo sp [_] = abort (show sp ++ ": do block must end in an expression")
desugarDo sp (stmt : rest) = case stmt of
  A.HsExprStmt _ expr -> do
    expr' <- desugarExpr expr
    rest' <- desugarDo sp rest
    pure (App (App (Var ">>") expr') rest')
  A.HsGenStmt _ pat expr -> do
    expr' <- desugarExpr expr
    rest' <- desugarDo sp rest
    fun <- desugarPatternLambda pat rest'
    pure (App (App (Var ">>=") expr') fun)
  A.HsLetStmt _ decls -> do
    binds <- desugarDecls decls
    rest' <- desugarDo sp rest
    pure (makeLet binds rest')

desugarPatternLambda :: A.HsPat -> Expr -> D Expr
desugarPatternLambda pat body = do
  arg <- freshName "arg"
  pat' <- desugarPattern pat
  pure (Lam arg (Match [Var arg] [Clause [pat'] (Body body)]))

desugarEnum :: Span -> Maybe A.HsExpr -> Maybe A.HsExpr -> Maybe A.HsExpr -> D Expr
desugarEnum sp Nothing _ _ = abort (show sp ++ ": enumeration has no starting value")
desugarEnum _ (Just from) thenExpr to = do
  from' <- desugarExpr from
  case (thenExpr, to) of
    (Nothing, Nothing) -> pure (App (Var "enumFrom") from')
    (Nothing, Just end) -> do
      end' <- desugarExpr end
      pure (App (App (Var "enumFromTo") from') end')
    (Just next, Nothing) -> do
      next' <- desugarExpr next
      pure (App (App (Var "enumFromThen") from') next')
    (Just next, Just end) -> do
      next' <- desugarExpr next
      end' <- desugarExpr end
      pure (App (App (App (Var "enumFromThenTo") from') next') end')

desugarListComp :: A.HsExpr -> [A.HsStmt] -> D Expr
desugarListComp body [] = do
  body' <- desugarExpr body
  pure (listExpression [body'])
-- A variable generator never fails. Its singleton output is a map, and
-- trailing guards filter the input in source order, without allocating a
-- singleton and an append thunk for each element.
desugarListComp body (A.HsGenStmt _ (A.PVar _ n) xs:rest) | all isGuard rest = do
  source <- desugarExpr xs
  guards <- mapM desugarExpr [g | A.HsExprStmt _ g <- rest]
  value <- desugarExpr body
  let apply f e input = App (App (Var f) (Lam n e)) input
  pure (apply "map" value (foldl (\acc g -> apply "filter" g acc) source guards))
  where
    isGuard (A.HsExprStmt _ _) = True
    isGuard _ = False
desugarListComp body (qual : rest) = case qual of
  A.HsGenStmt _ pat expr -> do
    expr' <- desugarExpr expr
    arg <- freshName "comp"
    pat' <- desugarPattern pat
    yes <- desugarListComp body rest
    let fun = Lam arg (Match [Var arg]
          [ Clause [pat'] (Body yes)
          , Clause [PWild] (Body (Var "[]"))
          ])
    pure (App (App (Var "concatMap") fun) expr')
  A.HsLetStmt _ decls -> do
    binds <- desugarDecls decls
    rest' <- desugarListComp body rest
    pure (makeLet binds rest')
  A.HsExprStmt _ cond -> do
    cond' <- desugarExpr cond
    rest' <- desugarListComp body rest
    pure (Match [cond']
      [ Clause [PCon "True" []] (Body rest')
      , Clause [PCon "False" []] (Body (Var "[]"))
      ])

listExpression :: [Expr] -> Expr
listExpression [] = Var "[]"
listExpression (expr : rest) =
  App (App (Var ":") expr) (listExpression rest)

-- Patterns ------------------------------------------------------------------

desugarPattern :: A.HsPat -> D Pattern
desugarPattern pat = case pat of
  A.PVar _ name -> pure (PVar name)
  A.PWild _ -> pure PWild
  A.PCon _ name pats -> do
    pats' <- mapM desugarPattern pats
    pure (PCon (joinQName name) pats')
  A.PInfix _ left op right -> do
    left' <- desugarPattern left
    right' <- desugarPattern right
    pure (PCon (joinQName op) [left', right'])
  A.PInfixChain sp _ _ -> abort (show sp ++
    ": unresolved pattern operator chain; run resolveFixities before desugarModule")
  A.PIntLit sp value -> fmap PLit (checkedInt sp value)
  A.PNegInt _ value -> pure (PLit (negativeInt value))
  A.PCharLit _ value -> pure (PLit (LChar value))
  A.PStrLit _ value -> pure (stringPattern value)
  A.PTuple sp pats -> do
    con <- tupleConstructor sp (length pats)
    pats' <- mapM desugarPattern pats
    pure (PCon con pats')
  A.PList _ pats -> do
    pats' <- mapM desugarPattern pats
    pure (listPattern pats')
  A.PAs _ name sub -> do
    sub' <- desugarPattern sub
    pure (PAs name sub')
  A.PTilde _ sub -> do
    source <- freshName "lazy"
    fmap (PDelayed source) (desugarPattern sub)
  A.PBang _ sub -> fmap PForce (desugarPattern sub)

stringPattern :: String -> Pattern
stringPattern chars = listPattern (map (PLit . LChar) chars)

listPattern :: [Pattern] -> Pattern
listPattern [] = PCon "[]" []
listPattern (pat : rest) = PCon ":" [pat, listPattern rest]

tupleConstructor :: Span -> Int -> D String
tupleConstructor _ 0 = pure "()"
tupleConstructor sp 1 = abort (show sp ++ ": one-element tuples are not supported")
tupleConstructor _ arity = pure ('(' : replicate (arity - 1) ',' ++ ")")

-- Names and constructors ----------------------------------------------------

joinQName :: A.QName -> String
joinQName [] = ""
joinQName [name] = name
joinQName (part : rest) = part ++ "." ++ joinQName rest

builtinConstructors :: [ConInfo]
builtinConstructors =
  [ ConInfo "False" 4 0 [0]
  , ConInfo "True" 5 0 [0]
  , ConInfo "()" 6 0 [0]
  , ConInfo "[]" 3 0 [0]
  , ConInfo ":" 2 2 [0]
  ]

moduleConstructors :: [A.HsDecl] -> [ConInfo]
moduleConstructors decls = ordinary ++ tuples
  where
    ordinary = builtinConstructors ++ userConstructors 10 decls
    next = maximum [tag | ConInfo _ tag _ _ <- ordinary] + 1
    tuples = [ConInfo ('(' : replicate (n-1) ',' ++ ")") (next+n-2) n [0] | n <- [2..62]]

userConstructors :: Int -> [A.HsDecl] -> [ConInfo]
userConstructors _ [] = []
userConstructors tag (decl : rest) = case decl of
  A.HsDataDecl _ _ _ _ cons _ ->
    addConstructors tag cons rest
  A.HsNewtypeDecl _ _ _ _ con _ ->
    addConstructors tag [con] rest
  _ -> userConstructors tag rest
  where
    addConstructors nextTag cons later = case cons of
      [] -> userConstructors nextTag later
      con : cons' ->
        let (name, fields) = constructorShape con
            -- Nullary data has no fields to force. Its spare entry word is
            -- the local Enum ordinal, independent of global constructor tags.
            mask = if null fields then [nextTag - tag] else if length fields <= 32
                     then [foldr bit 0 fields] else map (\field -> bit field 0) fields
        in ConInfo name nextTag (length fields) mask : addConstructors (nextTag + 1) cons' later
    bit (A.HTStrict _ _) mask = 1 + 2 * mask
    bit _ mask = 2 * mask

constructorShape :: A.HsConDecl -> (String, [A.HsType])
constructorShape (A.HsConDecl _ name fields) = (name, fields)
constructorShape (A.HsRecConDecl _ name fields) = (name, map snd fields)

-- Closure conversion state --------------------------------------------------

type C a = Pass CState a
data Demand = Demand (String -> Int -> Int) ([Bind] -> Expr -> Maybe (String,Expr)) (Expr -> Bool)
type Selector = String -> [String] -> Expr -> Maybe Entry
data CState = CState Int [LClosure] (Maybe Demand) Selector

freshClosureName :: C String
freshClosureName = Pass (\(CState n closures demand select) ->
  Right ('\0' : "closure" ++ show n, CState (n + 1) closures demand select))

addClosure :: LClosure -> C ()
addClosure closure = modify (\(CState n closures demand select) -> CState n (closure : closures) demand select)

getDemand :: C (Maybe Demand)
getDemand = inspect (\(CState _ _ d _) -> d)

-- | Convert all Core bindings to static or dynamically allocated closures.
closureConvert :: CoreModule -> Either String LModule
closureConvert = closureConvertWith Nothing (\_ _ _ -> Nothing)

-- Select workers before allocating any lazy argument closures. An ineligible
-- definition takes exactly the same conversion path as an unoptimized one.
closureConvertWith :: Maybe Demand -> Selector -> CoreModule -> Either String LModule
closureConvertWith demand select (CoreModule binds constructors) =
  case duplicateTopNames binds of
    Just name -> Left ("duplicate top-level binding for '" ++ name ++ "'")
    Nothing -> case runPass (mapM_ (convertTopBind select) binds) (CState 0 [] demand select) of
      Left err -> Left err
      Right ((), CState _ closures _ _) ->
        Right (LModule (reverse closures) (map bindName binds) constructors)

duplicateTopNames :: [Bind] -> Maybe String
duplicateTopNames = check Vacant
  where
    check _ [] = Nothing
    check seen (Bind name _:rest) = case findName name seen of
      Just _ -> Just name
      Nothing -> check (insertName (name,()) seen) rest

bindName :: Bind -> String
bindName (Bind name _) = name

convertTopBind :: Selector -> Bind -> C ()
convertTopBind select (Bind name expr) = case expr of
  Lam _ _ -> do
    let (params, body) = lambdaSpine expr
    body' <- case select name params body of
      Nothing -> convertExpr params body
      Just (Replace worker) -> pure worker
      Just (Checked worker) -> fmap (LChecked worker) (convertExpr params body)
      Just (Guarded predicate worker) -> fmap (LWorker predicate worker . Just) (convertExpr params body)
      Just (Dynamic slots worker) -> fmap (LDynamic slots worker) (convertExpr params body)
    addFunction name name [] params body'
  _ -> do
    body' <- convertExpr [] expr
    addClosure (LClosure name LThunk [] [] body')

lambdaSpine :: Expr -> ([String], Expr)
lambdaSpine (Lam param body) =
  let (params, result) = lambdaSpine body
  in (param : params, result)
lambdaSpine expr = ([], expr)

-- A local recursive reference has the binder's ID, not the generated
-- closure's label. At a saturated self-call the environment is unchanged.
-- Only propagate tail position through constructs that return the result
-- directly. In particular, a trial still needs to inspect its result.
addFunction :: String -> String -> [String] -> [String] -> LExpr -> C ()
addFunction name label captured params body = do
  mode <- getDemand
  let entry = case mode of { Nothing -> body; Just _ -> loop body }
  addClosure (LClosure label LFun captured params entry)
  where
    loop e@(LApp _ _) = call e []
      where
        call (LApp f x) args = call f (x:args)
        call (LVar f) args | f == name && length args == length params = LRecur (1+length captured) args
        call _ _ = e
    loop (LMatch xs cs) = LMatch xs (map clause cs)
    loop (LLet bs e) = LLet bs (loop e)
    loop (LStrict n x e) = LStrict n x (loop e)
    loop (LChecked w e) = LChecked w (loop e)
    loop (LWorker p w (Just e)) = LWorker p w (Just (loop e))
    loop (LDynamic slots w e) = LDynamic slots w (loop e)
    loop e = e
    clause (LClause ps (LBody e)) = LClause ps (LBody (loop e))
    clause (LClause ps (LGuards gs)) = LClause ps (LGuards [(g,loop e) | (g,e) <- gs])
    clause c = c

-- The [String] argument is the set of variables that are lexically capturable
-- in the current closure.  Globals and builtins are intentionally absent.
convertExpr :: [String] -> Expr -> C LExpr
convertExpr available expr = case expr of
  Var name -> pure (LVar name)
  Lit literal -> pure (LLit literal)
  RunKernel args entry -> do
    -- As with user functions, keep argument evaluation in the entry. A
    -- consumer inside a lazy tuple must not force its bounds at allocation.
    name <- freshClosureName
    let n = length args
    addClosure (LClosure name LFun [] (replicate n "") entry)
    convertApp available (Var name) args
  -- When a primitive already demands n first, let the evaluator suspend
  -- its update instead of entering the RHS on the native stack. This also
  -- works for recursive calls through a callback, in both compiler modes.
  Let binds (App (App (Var "seq") (Var n)) body@(App (App (Var op) x) y))
    | op `elem` ["+","-","*","div","mod","quot","rem"],
      case (x,y) of { (Var v,_) -> n == v; (Lit (LInt _),Var v) -> n == v; _ -> False } ->
        convertLet available binds body
  -- Peel strict bindings in demand order, not declaration order. Later
  -- bindings may use a peeled value; never split a recursive dependency.
  Let binds (App (App (Var "seq") (Var n)) body)
    | Just rhs <- lookup n [(v,e) | Bind v e <- binds],
      not (any (`elem` map bindName binds) (freeVarsExpr rhs)) ->
        forceLocal available binds body n rhs
  App (App (Var "seq") a) b -> do
    value <- convertForced available a
    next <- convertExpr available b
    pure (LStrict "\0seq" value next)
  -- When a connective returns its right operand, transfer directly to
  -- that expression. In particular a recursive call remains in tail position.
  App (App (Var op) a) b | op == "&&" || op == "||" -> do
    mode <- getDemand
    case mode of
      Nothing -> convertApp available expr []
      Just _ -> do
        test <- convertTest available a
        next <- convertExpr available b
        let arm tag result = LClause [PCon tag []] (LBody result)
            yes = if op == "&&" then next else LVar "True"
            no = if op == "||" then next else LVar "False"
        pure (LMatch [test] [arm "True" yes,arm "False" no])
  App _ _ -> convertApp available expr []
  Lam _ _ -> do
    let captured = captures available expr
        (params, body) = lambdaSpine expr
    name <- freshClosureName
    body' <- convertExpr (params ++ captured) body
    select <- inspect (\(CState _ _ _ s) -> s)
    let entry = case if null captured then select name params body else Nothing of
          Just (Guarded False w) -> LWorker False w (Just body')
          _ -> body'
    addClosure (LClosure name LFun captured params entry)
    pure (LMakeClosure name captured)
  Let binds body -> do
    demand <- getDemand
    case demand of
      Just (Demand _ pick _) | Just (n,rhs) <- pick binds body -> forceLocal available binds body n rhs
      _ -> convertLet available binds body
  Match xs rows -> convertMatch convertExpr available xs rows

-- Only the selected result inherits a surrounding demand. Tests, scrutinees
-- and guard failures have the same evaluation order in either context.
type Convert = [String] -> Expr -> C LExpr

convertMatch :: Convert -> [String] -> [Expr] -> [Clause] -> C LExpr
convertMatch result available [test] rows@[Clause [PCon "True" []] (Body _),Clause [PCon "False" []] (Body _)] = do
  condition <- convertTest available test
  arms <- mapM (convertClause result available) rows
  pure (LMatch [condition] arms)
-- A variable or wildcard in the first clause may never demand the
-- scrutinee. Keep it shared if subsequent guarded clauses need it.
convertMatch result available [x] rows@(Clause [pat] _ : _) | irrefutable pat = do
  (bindings, arg) <- convertArgument available x
  arms <- mapM (convertClause result available) rows
  let matched = LMatch [arg] arms
  pure (if null bindings then matched else LLet bindings matched)
convertMatch result available xs rows = do
  scruts <- mapM (convertForced available) xs
  arms <- mapM (convertClause result available) rows
  pure (LMatch scruts arms)

irrefutable :: Pattern -> Bool
irrefutable PWild = True
irrefutable (PVar _) = True
irrefutable (PAs _ p) = irrefutable p
irrefutable (PDelayed _ _) = True
irrefutable _ = False

forceLocal :: [String] -> [Bind] -> Expr -> String -> Expr -> C LExpr
forceLocal available binds body n rhs = do
  value <- convertForced available rhs
  let rest = [b | b@(Bind v _) <- binds,v /= n]
  next <- convertExpr (n:available) (if null rest then body else Let rest body)
  pure (LStrict n value next)

-- A strict region ends at a call, binder, or potentially failing operation.
-- The variable vector is in first-demand order. Repeated leaves share one
-- unboxing, and intermediate results never become heap nodes. Tail calls
-- into lazy arithmetic still use the runtime's pending-update stack.
scalarRegion :: Expr -> Maybe LExpr
scalarRegion e@(App (App (Var root) _) _) | root /= "min" && root /= "max" =
  let names = distinctNames (leaves e)
      slots = zip names [0..]
      leaves (Var n) = [n]
      leaves (App (App (Var _) x) y) = leaves x ++ leaves y
      leaves _ = []
      term (Var n) = case lookup n slots of
        Just i -> Just (KSlot i)
        Nothing -> Nothing
      term (Lit (LInt n)) = Just (KLit n)
      term (App (App (Var op) x) y) | total op y = do
        a <- term x
        b <- term y
        pure (KBin op a b)
      term _ = Nothing
      total op (Lit (LInt d)) | d > 0 && op `elem` ["quot","rem","div","mod"] = True
      -- A surrounding machine arithmetic primitive fixes both operands
      -- to Int. Without that context min/max must keep generic ordering.
      total op _ = op `elem` ["+","-","*","min","max"]
  in case term e of
    Just tree | null (drop 32 names) -> Just (LScalar names tree)
    _ -> Nothing
scalarRegion _ = Nothing

convertForced :: [String] -> Expr -> C LExpr
convertForced available e = do
  demand <- getDemand
  case (demand,e) of
    (Just _,Match xs rows) -> convertMatch convertForced available xs rows
    (Just _,App (App (Var op) a) b) | op == "min" || op == "max" -> do
      left <- convertForced available a
      right <- convertForced available b
      name <- freshClosureName
      pure (LStrict name left (LApp (LApp (LVar op) (LVar name)) right))
    (Just _,_) -> case scalarRegion e of
      Just scalar -> pure scalar
      Nothing -> convertExpr available e
    _ -> convertExpr available e

-- Only emitTest consumes these spines. Its jumps guard the right operand,
-- so neither operand needs to be captured by a temporary argument thunk.
convertTest :: [String] -> Expr -> C LExpr
convertTest available (App (App (Var op) x) y) | op == "&&" || op == "||" = do
  a <- convertTest available x
  b <- convertTest available y
  pure (LApp (LApp (LVar op) a) b)
convertTest available (App (Var "not") x) = fmap (LApp (LVar "not")) (convertTest available x)
convertTest available e = convertForced available e

-- Allocate argument thunks together so a saturated call still has a visible
-- application spine. A proved first demand can consume a scalar producer
-- directly. Keep arbitrary recursive expressions behind an update frame.
convertApp :: [String] -> Expr -> [Expr] -> C LExpr
convertApp available (App f a) args = convertApp available f (a : args)
convertApp available f args = do
  demand <- getDemand
  let projection (App (Var p) x) path | p == "fst" || p == "snd" =
        projection x ((if p == "fst" then '1' else '2'):path)
      projection (Var root) path@(_:_) = Just (LProject root path)
      projection _ _ = Nothing
      -- Only enter a projection at the head of an application. In a lazy
      -- argument convertArgument still owns the enclosing thunk.
  case (demand,args) of
    (Just _,x:xs) | Just fun <- projection (App f x) [] -> apply fun (-1) xs
    _ -> do
      fun <- convertExpr available f
      let first = case (demand,f) of { (Just (Demand d _ _),Var n) -> d n (length args); _ -> -1 }
      apply fun first args
  where
    apply fun first xs = do
      pieces <- mapM (argument first) (zip [0..] xs)
      let binds = concatMap fst pieces
          call = foldl LApp fun (map snd pieces)
      pure (if null binds then call else LLet binds call)
    argument first (i,e) | i == first, Just x <- scalarRegion e = pure ([],x)
    argument _ (_,e) = convertArgument available e

-- Function and constructor arguments are call-by-need. Variables, literals,
-- lambdas and small products with entirely lazy fields can be passed directly.
-- Besides preserving laziness, this is what makes recursive data definitions
-- such as `repeat x = x : repeat x` terminate when only a prefix is demanded.
convertArgument :: [String] -> Expr -> C ([LBind], LExpr)
convertArgument available expr = case expr of
  Var _ -> direct
  Lit _ -> direct
  Lam _ _ -> direct
  App (Var f) x | small x -> delay f [x]
  App (App (Var f) x) y | f /= "seq" && small x && small y -> delay f [x,y]
  _ -> do
    mode <- getDemand
    case mode of
      Just (Demand _ _ ready) | ready expr -> direct
      _ -> do
        let captured = captures available expr
        closureName <- freshClosureName
        body' <- convertExpr captured expr
        addClosure (LClosure closureName LThunk captured [] body')
        let binder = closureName ++ "_arg"
        pure ([LBind binder closureName LThunk captured], LVar binder)
  where
    small (Var _) = True
    small (Lit (LInt n)) = immediateInt n
    small (Lit (LChar _)) = True
    small _ = False
    delay f args = do
      values <- mapM (convertExpr available) args
      pure ([], LDelay f values)
    direct = do
      expr' <- convertExpr available expr
      pure ([], expr')

convertLet :: [String] -> [Bind] -> Expr -> C LExpr
convertLet available binds body = do
  let names = map bindName binds
      recursiveAvailable = names ++ available
  binds' <- mapM (convertLocalBind recursiveAvailable) binds
  body' <- convertExpr recursiveAvailable body
  pure (LLet binds' body')

convertLocalBind :: [String] -> Bind -> C LBind
convertLocalBind recursiveAvailable (Bind name expr) = do
  let captured = captures recursiveAvailable expr
  closureName <- freshClosureName
  case expr of
    Lam _ _ -> do
      let (params, body) = lambdaSpine expr
      select <- inspect (\(CState _ _ _ s) -> s)
      -- A complete worker replaces self references with jumps. An escaping
      -- function still has its ordinary curried entry, now with no captures.
      case if all (==name) captured then select name params body else Nothing of
        Just (Replace worker) -> do
          addClosure (LClosure closureName LFun [] params worker)
          pure (LBind name closureName LFun [])
        Just (Guarded predicate worker) -> do
          lazy <- convertExpr (params ++ captured) body
          addFunction name closureName captured params (LWorker predicate worker (Just lazy))
          pure (LBind name closureName LFun captured)
        _ -> do
          body' <- convertExpr (params ++ captured) body
          addFunction name closureName captured params body'
          pure (LBind name closureName LFun captured)
    _ -> do
      body' <- convertExpr captured expr
      addClosure (LClosure closureName LThunk captured [] body')
      pure (LBind name closureName LThunk captured)

convertClause :: Convert -> [String] -> Clause -> C LClause
convertClause result available (Clause original right) = do
  let parts = map delayPattern original
      pats = map fst parts
      bound = uniqueNames (concatMap patternBinders pats)
  right' <- convertRight result (bound ++ available) (wrapRight (concatMap snd parts) right)
  pure (LClause pats right')

delayPattern :: Pattern -> (Pattern,[Bind])
delayPattern (PDelayed source p) = (PVar source,projections source p)
delayPattern (PCon name ps) =
  let parts = map delayPattern ps in (PCon name (map fst parts),concatMap snd parts)
delayPattern (PAs n p) = case delayPattern p of
  (q,bs) -> (PAs n q,bs)
delayPattern (PForce p) = case delayPattern p of
  (q,bs) -> (PForce q,bs)
delayPattern p = (p,[])

convertRight :: Convert -> [String] -> Right -> C LRight
convertRight result available (Body body) = fmap LBody (result available body)
-- A trial produces a success wrapper, not the selected value itself.
convertRight _ available (Trial e) = fmap LTrial (convertExpr available e)
convertRight result available (Guards guards) = do
  guards' <- mapM convertGuard guards
  pure (LGuards guards')
  where
    convertGuard (guard, expr) = do
      guard' <- convertTest available guard
      expr' <- result available expr
      pure (guard', expr')

captures :: [String] -> Expr -> [String]
captures [] _ = []
captures available expr =
  filter (\name -> name `elem` available) (freeVarsExpr expr)

-- Free variables ------------------------------------------------------------

freeVarsExpr :: Expr -> [String]
freeVarsExpr expr = case expr of
  Var name -> [name]
  Lit _ -> []
  RunKernel args _ -> uniqueNames (concatMap freeVarsExpr args)
  App _ _ -> uniqueNames (appVars expr [])
  Lam param body -> filter (/= param) (freeVarsExpr body)
  Let binds body ->
    let names = map bindName binds
        withoutGroup vars = filter (\name -> not (name `elem` names)) vars
        rhsVars = concatMap (\(Bind _ rhs) -> withoutGroup (freeVarsExpr rhs)) binds
    in uniqueNames (rhsVars ++ withoutGroup (freeVarsExpr body))
  Match scruts clauses -> uniqueNames
    (concatMap freeVarsExpr scruts ++ concatMap freeVarsClause clauses)
  where
    appVars (App f x) rest = appVars f (freeVarsExpr x ++ rest)
    appVars e rest = freeVarsExpr e ++ rest

freeVarsClause :: Clause -> [String]
freeVarsClause (Clause pats right) =
  let bound = concatMap patternBinders pats
  in filter (\name -> not (name `elem` bound)) (freeVarsRight right)

freeVarsRight :: Right -> [String]
freeVarsRight (Body body) = freeVarsExpr body
freeVarsRight (Trial body) = freeVarsExpr body
freeVarsRight (Guards guards) = uniqueNames
  (concatMap (\(guard, expr) -> freeVarsExpr guard ++ freeVarsExpr expr) guards)

patternBinders :: Pattern -> [String]
patternBinders pat = case pat of
  PVar name -> [name]
  PWild -> []
  PCon _ pats -> concatMap patternBinders pats
  PLit _ -> []
  PAs name sub -> name : patternBinders sub
  PForce sub -> patternBinders sub
  PDelayed _ sub -> patternBinders sub

unionNames :: [String] -> [String] -> [String]
unionNames first second = uniqueNames (first ++ second)

uniqueNames :: [String] -> [String]
uniqueNames = distinctNames
