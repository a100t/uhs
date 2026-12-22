-- Lexical renaming.  Binding occurrences receive unique internal names while
-- unresolved names are left alone for the later import/module resolver.

module Uhs.Ren where

import Uhs.Ast
import Uhs.SrcLoc
import Uhs.Index
import Uhs.Pass

data NameScope = TopName | LocalName

data NameInfo = NameInfo Int String Span NameScope

nameId :: NameInfo -> Int
nameId (NameInfo i _ _ _) = i

nameSource :: NameInfo -> String
nameSource (NameInfo _ n _ _) = n

nameDefSpan :: NameInfo -> Span
nameDefSpan (NameInfo _ _ s _) = s

nameScope :: NameInfo -> NameScope
nameScope (NameInfo _ _ _ sc) = sc

type RenTable = [(String, NameInfo)]
type Bindings = [(String,String)]
data Env = Env Bindings (Names String)

extend :: Bindings -> Env -> Env
extend names (Env locals globals) = Env (names ++ locals) globals

resolveLocal :: Env -> String -> Maybe String
resolveLocal (Env locals globals) n = case lookup n locals of
  Nothing -> findName n globals
  Just x -> Just x

data RenState = RenState Int RenTable

type R a = Pass RenState a

-- NUL cannot occur in a source identifier or operator, so these names cannot
-- collide with user names.  Code generators should use the numeric suffix.
internalName :: Int -> String
internalName i = '\0' : show i

fresh :: NameScope -> String -> Span -> R String
fresh scope n sp = Pass (\(RenState i tbl) ->
  let i' = i + 1
      v = case n of
        '\0':'e':'v':':':_ -> "\0ev:" ++ show i' ++ dropWhile (/= '\0') (drop 1 n)
        _ -> internalName i'
      info = NameInfo i' n sp scope
  in Right (v, RenState i' ((v, info) : tbl)))

resolveString :: Env -> String -> String
resolveString env n = case resolveLocal env n of
  Just v -> v
  Nothing -> n

resolveQName :: Env -> QName -> QName
resolveQName env [n] = [resolveString env n]
resolveQName env [m,n] = case resolveLocal env (m ++ "." ++ n) of
  Nothing -> [m,n]
  Just resolved -> [resolved]
resolveQName _ q = q

-- | Rename a complete module.  Free names are deliberately preserved: import
-- resolution is a separate phase and single-module renaming must not reject
-- references to Prelude or imported modules.
renameModule :: HsModule -> Either String (HsModule, RenTable)
renameModule (HsModule sp mn ex im ds) =
  case runPass (renameGroup TopName (Env [] Vacant) ds) (RenState 0 []) of
    Left err -> Left err
    Right ((ds', _), RenState _ tbl) ->
      Right (HsModule sp mn ex im ds', reverse tbl)

-- Binding-group collection --------------------------------------------------

data BindKind = FunKind | PatKind
data Binder = Binder String String BindKind

binderEnv :: [Binder] -> Bindings
binderEnv = map (\(Binder n v _) -> (n, v))

duplicate :: String -> Span -> R a
duplicate n sp = abort (show sp ++ ": duplicate binding for '" ++ n ++ "'")

-- Preserve source-order ID assignment, but don't re-scan all preceding
-- declarations for every equation in a large module or instance group.
collectGroup :: NameScope -> [HsDecl] -> R [Binder]
collectGroup scope ds = go Vacant [] (concatMap entries ds)
  where
    entries (HsForeignImport sp _ _ n _) = [(n,sp,PatKind)]
    entries (HsFunBind _ (HsMatch sp n _ _: _)) = [(n,sp,FunKind)]
    entries (HsPatBind _ p _) = [(n,sp,PatKind) | (n,sp) <- patBinders p]
    entries _ = []
    go _ bs [] = pure bs
    go seen bs ((n,sp,kind):rest) = case (findName n seen,kind) of
      (Just FunKind,FunKind) -> go seen bs rest
      (Just _,_) -> duplicate n sp
      (Nothing,_) -> do
        v <- fresh scope n sp
        go (insertName (n,kind) seen) (Binder n v kind:bs) rest

patBinders :: HsPat -> [(String, Span)]
patBinders p = case p of
  PVar sp n -> [(n, sp)]
  PCon _ _ ps -> concatMap patBinders ps
  PInfix _ l _ r -> patBinders l ++ patBinders r
  PInfixChain _ a ops -> patBinders a ++ concatMap (\(_, _, q) -> patBinders q) ops
  PTuple _ ps -> concatMap patBinders ps
  PList _ ps -> concatMap patBinders ps
  PAs sp n q -> (n, sp) : patBinders q
  PTilde _ q -> patBinders q
  PBang _ q -> patBinders q
  _ -> []

checkUnique :: [(String, Span)] -> R ()
checkUnique = go []
  where
    go _ [] = pure ()
    go seen ((n, sp) : rest) =
      if n `elem` seen then duplicate n sp else go (n : seen) rest

renameGroup :: NameScope -> Env -> [HsDecl] -> R ([HsDecl], Env)
renameGroup scope outer ds = do
  bs <- collectGroup scope ds
  let -- A local result-constrained function needs the same evidence as a
      -- top-level one. Its fresh name keeps nested helpers disjoint.
      families = [(n,"@cls:" ++ marker ++ ":Uhs.Read:Read:") |
        HsTypeSig _ ns (Just (HsContext [HTApp _ (HTCon _ "Read") (HTVar _ a)])) (HTFun _ _ result) <- ds,
        marker <- [resultMarker a result],not (null marker),n <- ns]
      resultMarker a (HTVar _ b) | a == b = "y"
      resultMarker a (HTApp _ _ (HTVar _ b)) | a == b = "ya"
      resultMarker _ _ = ""
      mark (n,v) =
        let inferred = resolveLocal outer ("\0local:" ++ v)
            tag = case lookup n families of { Nothing -> inferred; other -> other }
        in (n,maybe v (\family -> "\0q:" ++ family ++ v) tag)
      env = extend (map mark (binderEnv bs)) outer
  ds' <- mapM (renameDecl env) ds
  pure (ds', env)

-- A shared fresh supply makes local names from different source units
-- disjoint. Only the bindings of this unit contribute to its interface.
renameUnit :: Int -> String -> Bindings -> Bindings -> [HsDecl] -> Either String ([HsDecl],Bindings,RenTable,Int)
renameUnit start unit imported constraints ds = case runPass action (RenState start []) of
  Left err -> Left err
  Right ((decls,own),RenState end table) -> Right (decls,own,reverse (map update table),end)
  where
    mark n v = case lookup n constraints of
      Nothing -> v
      Just family -> "\0q:" ++ family ++ v
    update (v,info@(NameInfo _ n _ TopName)) = (mark n v,info)
    update other = other
    action = do
      bs <- collectGroup TopName ds
      let own = [(n,mark n v) | (n,v) <- binderEnv bs]
          qualified = [(unit ++ "." ++ n,v) | (n,v) <- own]
          env = Env [] (indexNames (own ++ imported ++ qualified))
      decls <- mapM (renameDecl env) ds
      pure (decls,own)

-- Declarations and right-hand sides ---------------------------------------

renameDecl :: Env -> HsDecl -> R HsDecl
renameDecl env d = case d of
  HsForeignImport sp convention symbol n ty ->
    pure (HsForeignImport sp convention symbol (resolveString env n) ty)
  HsFunBind sp ms -> do
    ms' <- mapM (renameMatch env) ms
    pure (HsFunBind sp ms')
  HsPatBind sp (PVar _ n) rhs | take 3 (resolveString env n) == "\0q:" ->
    renameDecl env (HsFunBind sp [HsMatch sp n [] rhs])
  HsPatBind sp p rhs -> do
    p' <- renameExistingPat env p
    rhs' <- renameRhs env rhs
    pure (HsPatBind sp p' rhs')
  HsTypeSig sp ns ctx ty ->
    pure (HsTypeSig sp (map (resolveString env) ns) ctx ty)
  HsClassDecl sp ctx n tvs ds -> do
    (ds', _) <- renameGroup TopName env ds
    pure (HsClassDecl sp ctx n tvs ds')
  HsInstDecl sp ctx ty ds -> do
    (ds', _) <- renameGroup LocalName env ds
    pure (HsInstDecl sp ctx ty ds')
  _ -> pure d

renameMatch :: Env -> HsMatch -> R HsMatch
renameMatch env (HsMatch sp n ps rhs) = do
  checkUnique (concatMap patBinders ps)
  (ps', env') <- renameFreshPatList env ps
  rhs' <- renameRhs env' rhs
  pure (HsMatch sp (resolveString env n) ps' rhs')

renameRhs :: Env -> HsRhs -> R HsRhs
renameRhs env rhs = case rhs of
  HsTrialRhs s e ws -> do
    (ws', env') <- renameGroup LocalName env ws
    e' <- renameExpr env' e
    pure (HsTrialRhs s e' ws')
  HsUnRhs e ws -> do
    (ws', env') <- renameGroup LocalName env ws
    e' <- renameExpr env' e
    pure (HsUnRhs e' ws')
  HsGuardRhs sp gs ws -> do
    (ws', env') <- renameGroup LocalName env ws
    gs' <- mapM (renameGuard env') gs
    pure (HsGuardRhs sp gs' ws')

renameGuard :: Env -> (Span, HsExpr, HsExpr) -> R (Span, HsExpr, HsExpr)
renameGuard env (sp, g, e) = do
  g' <- renameExpr env g
  e' <- renameExpr env e
  pure (sp, g', e')

-- Patterns -----------------------------------------------------------------

renameExistingPat :: Env -> HsPat -> R HsPat
renameExistingPat env p = pure (walk p)
  where
    walk pat = case pat of
      PVar s n -> PVar s (resolveString env n)
      PCon s q ps -> PCon s q (map walk ps)
      PInfix s l op r -> PInfix s (walk l) op (walk r)
      PInfixChain s a ops -> PInfixChain s (walk a) [(loc,op,walk q) | (loc,op,q) <- ops]
      PTuple s ps -> PTuple s (map walk ps)
      PList s ps -> PList s (map walk ps)
      PAs s n q -> PAs s (resolveString env n) (walk q)
      PTilde s q -> PTilde s (walk q)
      PBang s q -> PBang s (walk q)
      _ -> pat

renameFreshPatList :: Env -> [HsPat] -> R ([HsPat], Env)
renameFreshPatList env [] = pure ([], env)
renameFreshPatList env (p : ps) = do
  (p', env') <- renameFreshPat env p
  (ps', env'') <- renameFreshPatList env' ps
  pure (p' : ps', env'')

renameFreshPat :: Env -> HsPat -> R (HsPat, Env)
renameFreshPat env p = do
  -- The caller already checked uniqueness. Allocate in source order and
  -- use the same substitution as for a recursive declaration group.
  bindings <- mapM allocate (patBinders p)
  let scope = extend bindings env
  renamed <- renameExistingPat scope p
  pure (renamed,scope)
  where
    allocate (n,sp) = do
      v <- fresh LocalName n sp
      pure (n,v)

-- Expressions --------------------------------------------------------------

renameExpr :: Env -> HsExpr -> R HsExpr
renameExpr env e = case e of
  HsVar sp ["\0missingField"] -> pure (HsVar sp ["undefined"])
  HsVar sp q -> pure (HsVar sp (resolveQName env q))
  HsApp sp f a -> do
    f' <- renameExpr env f
    a' <- renameExpr env a
    pure (HsApp sp f' a')
  HsInfixApp sp a op b -> do
    a' <- renameExpr env a
    b' <- renameExpr env b
    pure (HsInfixApp sp a' (resolveQName env op) b')
  HsOpChain sp a ops -> do
    a' <- renameExpr env a
    ops' <- mapM renameOp ops
    pure (HsOpChain sp a' ops')
  HsNegApp sp a -> do
    a' <- renameExpr env a
    pure (HsNegApp sp a')
  HsLambda sp ps body -> do
    checkUnique (concatMap patBinders ps)
    (ps', env') <- renameFreshPatList env ps
    body' <- renameExpr env' body
    pure (HsLambda sp ps' body')
  HsLet sp ds body -> do
    (ds', env') <- renameGroup LocalName env ds
    body' <- renameExpr env' body
    pure (HsLet sp ds' body')
  HsIf sp c a b -> do
    c' <- renameExpr env c
    a' <- renameExpr env a
    b' <- renameExpr env b
    pure (HsIf sp c' a' b')
  HsCase sp scrut alts -> do
    scrut' <- renameExpr env scrut
    alts' <- mapM (renameAlt env) alts
    pure (HsCase sp scrut' alts')
  HsDo sp stmts -> do
    (stmts', _) <- renameStmtList env stmts
    pure (HsDo sp stmts')
  HsTuple sp es -> do
    es' <- mapM (renameExpr env) es
    pure (HsTuple sp es')
  HsList sp es -> do
    es' <- mapM (renameExpr env) es
    pure (HsList sp es')
  HsEnum sp a b c -> do
    a' <- renameMaybeExpr env a
    b' <- renameMaybeExpr env b
    c' <- renameMaybeExpr env c
    pure (HsEnum sp a' b' c')
  HsListComp sp a qs -> do
    (qs', env') <- renameStmtList env qs
    a' <- renameExpr env' a
    pure (HsListComp sp a' qs')
  HsSectionL sp a op -> do
    a' <- renameExpr env a
    pure (HsSectionL sp a' (resolveQName env op))
  HsSectionR sp op a -> do
    a' <- renameExpr env a
    pure (HsSectionR sp (resolveQName env op) a')
  HsExprType sp a ty -> do
    a' <- renameExpr env a
    pure (HsExprType sp a' ty)
  _ -> pure e
  where
    renameOp (sp, op, a) = do
      a' <- renameExpr env a
      pure (sp, resolveQName env op, a')

renameMaybeExpr :: Env -> Maybe HsExpr -> R (Maybe HsExpr)
renameMaybeExpr _ Nothing = pure Nothing
renameMaybeExpr env (Just e) = do
  e' <- renameExpr env e
  pure (Just e')

renameAlt :: Env -> HsAlt -> R HsAlt
renameAlt env (HsAlt sp p rhs ws) = do
  checkUnique (patBinders p)
  (p', env1) <- renameFreshPat env p
  (ws', env2) <- renameGroup LocalName env1 ws
  rhs' <- renameRhs env2 rhs
  pure (HsAlt sp p' rhs' ws')

renameStmtList :: Env -> [HsStmt] -> R ([HsStmt], Env)
renameStmtList env [] = pure ([], env)
renameStmtList env (st : rest) = case st of
  HsGenStmt sp p e -> do
    e' <- renameExpr env e
    checkUnique (patBinders p)
    (p', env1) <- renameFreshPat env p
    (rest', env2) <- renameStmtList env1 rest
    pure (HsGenStmt sp p' e' : rest', env2)
  HsLetStmt sp ds -> do
    (ds', env1) <- renameGroup LocalName env ds
    (rest', env2) <- renameStmtList env1 rest
    pure (HsLetStmt sp ds' : rest', env2)
  HsExprStmt sp e -> do
    e' <- renameExpr env e
    (rest', env1) <- renameStmtList env rest
    pure (HsExprStmt sp e' : rest', env1)
