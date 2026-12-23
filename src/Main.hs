-- UHS compiler driver.

module Main where

import Uhs.Ast
import Uhs.Core
import Uhs.Diagnostic
import Uhs.Emit
import Uhs.EGraph
import Uhs.Lex
import Uhs.Link
import Uhs.Parse
import Uhs.Ren
import Uhs.Runtime
import Uhs.Type
import Uhs.Host

main :: IO ()
main = do
  args <- hostArgs
  driver True [] [] [] 0 args

driver :: Bool -> [String] -> [String] -> [String] -> Int -> [String] -> IO ()
driver optimize dirs cpp links mode args = case args of
    "--no-opt":rest -> driver False dirs cpp links mode rest
    "--emit-c":rest -> driver optimize dirs cpp links 1 rest
    "--emit-module":rest -> driver optimize dirs cpp links 2 rest
    "--link":path:rest -> driver optimize dirs cpp (fileArg path:links) mode rest
    "-imacros":path:rest -> driver optimize dirs (fileArg path:"-imacros":cpp) links mode rest
    "-i":dir:rest -> driver optimize (dir:dirs) cpp links mode rest
    ('-':'i':dir):rest | not (null dir) -> driver optimize (dir:dirs) cpp links mode rest
    "-XCPP":rest -> driver optimize dirs ("-traditional-cpp":cpp) links mode rest
    "-XAutoCPP":rest -> driver optimize dirs ("-XAutoCPP":"-traditional-cpp":cpp) links mode rest
    "-XNoImplicitPrelude":rest -> driver optimize dirs ("-XNoImplicitPrelude":cpp) links mode rest
    opt@('-':c:xs):rest | (c == 'D' || c == 'I') && not (null xs) -> driver optimize dirs (opt:cpp) links mode rest
    [input, "-o", output] | mode == 0 || null links -> do
      let root = reverse (dropWhile (\c -> c /= '/' && c /= '\\') (reverse input))
          options = Project (root:reverse (map directory dirs)) (reverse (filter (/= "-XNoImplicitPrelude") cpp))
                    (output ++ ".uhs.pp") ("-XNoImplicitPrelude" `elem` cpp)
      src <- readSource options input
      compiled <- compileFile options optimize input src
      case compiled of
        Left err -> report input src err
        Right code -> if mode == 0 then compileExecutable (reverse links) input src output code else do
          generated <- programCode (mode == 2) code
          hostWrite output generated
    _ -> do
      putStrLn "usage: uhs [-iDIR ...] [-XCPP | -XAutoCPP] [-DNAME=value -IDIR -imacros FILE] [--no-opt] [--link FILE ... | --emit-c | --emit-module] INPUT.hs -o OUTPUT"
      hostExit
  where
    directory dir = if null dir || last dir `elem` "/\\" then dir else dir ++ "/"

data Project = Project [String] [String] String Bool

readSource :: Project -> String -> IO String
readSource (Project _ flags tmp _) input = do
  exists <- hostExists input
  if not exists then report input "" "MODULE ERROR: cannot open input file" >> return ""
  else if null flags then hostRead input else if "-XAutoCPP" `elem` flags then do
    text <- hostRead input
    if any needsCPP (lines text) then preprocess else return text
  else preprocess
  where
    -- Ordinary Haskell comments and strings are not C input. Respect each
    -- unit's preprocessing request instead of running CPP on all imports.
    needsCPP line = case dropWhile (\c -> c == ' ' || c == '\t') line of
      '#':_ -> True
      '{':'-':'#':rest -> hasOption rest
      _ -> False
    hasOption [] = False
    hasOption s@(_:rest) = take 3 s == "CPP" || take 4 s == "-cpp" || hasOption rest
    preprocess = do
      ok <- runCC (["-E","-P","-x","c"] ++ filter (/= "-XAutoCPP") flags ++ [fileArg input,"-o",fileArg tmp])
      if ok then hostRead tmp else report input "" "C ERROR: preprocessing failed" >> return ""

runCC :: [String] -> IO Bool
runCC args = do
  platform <- hostEnv "OS"
  configured <- hostEnv "CC"
  let windows = platform == "Windows_NT"
      compiler = if null configured then (if windows then "gcc" else "cc") else configured
      quote = if windows then windowsQuote else shellQuote
      tool = if windows && compiler == "gcc" then "gcc" else quote compiler
  hostCommand (tool ++ " " ++ unwords (map quote args))

compileExecutable :: [String] -> String -> String -> String -> String -> IO ()
compileExecutable links input src output code = do
      let cfile = output ++ ".uhs.c"
      object <- hostEnv "UHS_RTS_OBJECT"
      generated <- programCode (not (null object)) code
      hostWrite cfile generated
      platform <- hostEnv "OS"
      let libs = if platform == "Windows_NT" then [] else ["-lm"]
          objects = if null object then [] else [fileArg object]
      let level = if null object then "-Os" else "-O2"
      ok <- runCC (["-std=c99",level,"-s",fileArg cfile] ++ objects ++ links ++ ["-o",fileArg output] ++ libs)
      if ok then return () else report input src "C ERROR: C compilation failed"

programCode :: Bool -> String -> IO String
programCode split generated = do
  home <- hostEnv "UHS_HOME"
  header <- if null home then return runtimeHeader else hostRead (home ++ "/rt/uhs.h")
  if split then return (header ++ "\n" ++ generated) else do
    tables <- if null home then return runtimeUnicode else hostRead (home ++ "/rt/unicode.h")
    runtime <- if null home then return runtimeImplementation else hostRead (home ++ "/rt/rt.c")
    let enabled = take (length platformFlag) generated == platformFlag
    adapter <- if not enabled then return "" else if null home then return runtimePlatform else hostRead (home ++ "/rt/platform.h")
    let flags = "\n#define UHS_STANDALONE 1\n#define UHS_NO_INVOKE_FALLBACK 1\n" ++ (if enabled then platformFlag else "")
    return (header ++ flags ++ tables ++ "\n" ++ runtime ++ "\n" ++ adapter ++ "\n" ++ generated)

platformFlag :: String
platformFlag = "#define UHS_WITH_PLATFORM 1\n"

report :: String -> String -> String -> IO ()
report input src err = do
  hostError (renderDiagnostic input src err)
  hostExit

-- Only force the source Prelude if the primitive environment isn't enough.
preludeLink :: Either String Linked
preludeLink = load emptyLink "Uhs.Base" >>= (\base -> load base "Uhs.Read")
  where
    load linked name = case standardSource name of
      Nothing -> Left "missing Prelude source"
      Just text -> parseSource text >>= linkUnit linked

parseSource :: String -> Either String HsModule
parseSource src = phase "LEX" (lexSource src) >>= (phase "PARSE" . parseModule)

compileFile :: Project -> Bool -> String -> String -> IO (Either String String)
compileFile options@(Project _ _ _ noPrelude) optimize input src = case parseSource src of
  Left err -> return (Left err)
  Right unit ->
    -- No imported or user instances may be missed. Restrict speculation
    -- to a self-contained module; any unresolved name, dictionary, type
    -- or generated constructor retries with the complete environment.
    let full = case preludeLink of
          Left err -> return (Left err)
          Right initial -> do
            linked <- loadUnit options [] initial input src unit
            return (finishProgram optimize linked)
    in if noPrelude || not (null (unitImports unit)) then full else
       case linkUnit emptyLink unit >>= finishProgram optimize of
         Left _ -> full
         ok -> return ok

-- Resolve relative to the entry file's directory, not the process working
-- directory. Completed interfaces are reused on diamond-shaped imports.
loadUnit :: Project -> [String] -> Linked -> String -> String -> HsModule -> IO Linked
loadUnit options@(Project roots _ _ noPrelude) active previous input src unit@(HsModule sp mn exports imports ds) = do
  ready <- dependencies previous (unitImports unit)
  let explicit = any (\(HsImport _ _ n _ _) -> n == "Prelude") imports
      scoped = if noPrelude && not explicit && take 1 input /= "<"
        then HsModule sp mn exports (HsImport noSpan False "Prelude" Nothing (ImpList []):imports) ds
        else unit
  case linkUnit ready scoped of
    Left err -> report input src err >> return previous
    Right linked -> return linked
  where
    stack = unitName unit : active
    dependencies linked [] = return linked
    dependencies linked@(Linked _ _ _ known _ _) (HsImport sp _ name _ _:rest) =
      let skip = dependencies linked rest
          failHere msg = report input src ("MODULE ERROR: " ++ show sp ++ ": " ++ msg) >> return linked
          suffix = map (\c -> if c == '.' then '/' else c) name ++ ".hs"
          candidates = map (\root -> root ++ suffix) roots
          include path text = case parseSource text of
            Left err -> report path text err >> return linked
            Right dep -> if unitName dep /= name
              then failHere ("expected module " ++ name ++ " but " ++ path ++ " declares " ++ unitName dep)
              else do
                next <- loadUnit options stack linked path text dep
                dependencies next rest
          locate [] = case standardSource name of
            Just text -> include ("<" ++ name ++ ">") text
            Nothing -> failHere ("cannot find module " ++ name ++ "\nhelp: expected a source file at " ++ unwords candidates)
          locate (path:paths) = do
            found <- hostExists path
            if not found then locate paths else do
              text <- readSource options path
              include path text
      in if name `elem` stack then failHere ("cyclic import of " ++ name ++ ": " ++ unwords (reverse (name:stack)))
         else case (library name,lookup name known) of
           (Just _,_) -> skip
           (_,Just _) -> skip
           _ -> locate candidates

finishProgram :: Bool -> Linked -> Either String String
finishProgram optimize (Linked _ state env interfaces groups table) = do
  mainName <- maybe (Left "RENAME ERROR: no top-level main binding") Right (findMain table)
  phase "TYPE" (validateEntry state table env mainName)
  let ds = concat (reverse groups)
      platform = any (\(n,_) -> n `elem` ["System.Process","System.Environment","System.Directory","Uhs.Time"]) interfaces
  core <- phase "CORE" (desugarModule (HsModule noSpan Nothing [] [] ds))
  let live = liveProgram mainName core
      prelude = [(key,n) | Just (Interface items _) <- [lookup "Uhs.Base" interfaces],
                  Export 'v' n key _ _ <- items,n `elem` ["take","last","drop"]]
      types = TypeInfo (localInts (evidenceOf state) ++ env)
  LModule closures tops cons <- phase "CORE" (if optimize then optimizeModule prelude types ds live else closureConvert live)
  native <- phase "CORE" (foreignClosures ds)
  code <- phase "CODEGEN" (emitModule mainName (LModule (native ++ closures) tops cons))
  pure (if platform then platformFlag ++ code else code)

findMain :: RenTable -> Maybe String
findMain [] = Nothing
findMain ((internal, NameInfo _ source _ scope) : rest) = case scope of
  TopName | source == "main" -> Just internal
  _ -> findMain rest

shellQuote :: String -> String
shellQuote s = "'" ++ concatMap quote s ++ "'"
  where
    quote '\'' = "'\\''"
    quote c = [c]

fileArg :: String -> String
fileArg s@('-':_) = "./" ++ s
fileArg s@('@':_) = "./" ++ s
fileArg s = s

windowsQuote :: String -> String
windowsQuote s
  | any (\c -> c `elem` "\"%!\r\n") s = error "unsafe command path on Windows"
  | otherwise = "\"" ++ s ++ "\""
