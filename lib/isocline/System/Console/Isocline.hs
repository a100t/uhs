-- Optional bindings for the Isocline 1.x terminal API. Add this source root
-- explicitly and link Isocline's C object when building a terminal program.
module System.Console.Isocline (withTerm, termWrite, termWriteLn, termFlush, Style, Fmt, style, plain, pre,
  CompletionEnv, Completion(..), completionsFor, completeFileName, completeWord, historyAdd, setHistory,
  enableAutoTab, setPromptMarker, styleDef, readlineExMaybe) where

import Foreign.C.String (CString, newCString, peekCString)
import Control.Exception (bracket_, bracket)
import Data.List (intersperse, isPrefixOf)
import Uhs.Callback

type Style = String
type Fmt = String

style :: Style -> Fmt -> Fmt
style "" content = content
style tag content = '[' : tag ++ "]" ++ content ++ "[/]"

plain :: String -> Fmt
plain text = if any (\c -> c == '[' || c == ']') text then "[!pre]" ++ text ++ "[/pre]" else text

pre :: Style -> String -> Fmt
pre tag text = style tag (plain text)

foreign import ccall "ic_term_init" initialize :: IO ()
foreign import ccall "ic_term_done" finish :: IO ()
foreign import ccall "ic_term_flush" termFlush :: IO ()
foreign import ccall "ic_term_write" output :: CString -> IO ()
foreign import ccall "ic_term_writeln" outputLine :: CString -> IO ()

withTerm :: IO a -> IO a
withTerm = bracket_ initialize finish

termWrite :: String -> IO ()
termWrite s = newCString s >>= output

termWriteLn :: String -> IO ()
termWriteLn s = newCString s >>= outputLine

foreign import ccall "ic_history_add" addEntry :: CString -> IO ()
foreign import ccall "ic_set_prompt_marker" setMarker :: CString -> CString -> IO ()
foreign import ccall "ic_style_def" defineStyle :: CString -> CString -> IO ()
foreign import ccall "uhs_ic_history" configureHistory :: CString -> Int -> IO ()
foreign import ccall "uhs_ic_autotab" setTab :: Int -> IO Int
foreign import ccall "uhs_ic_read" readInput :: CString -> Int -> Int -> IO CString
foreign import ccall "uhs_ic_release" releaseInput :: IO Int
foreign import ccall "uhs_ic_current" currentEnv :: IO Int
foreign import ccall "uhs_ic_highlight" highlight :: CString -> IO ()
foreign import ccall "uhs_ic_add" addCandidate :: Int -> CString -> CString -> CString -> CString -> IO Int
foreign import ccall "uhs_ic_filename" filename :: Int -> CString -> Int -> CString -> CString -> IO ()

historyAdd s = newCString s >>= addEntry
setHistory path count = do { p <- newCString path; configureHistory p count }
enableAutoTab enabled = fmap (/=0) (setTab (if enabled then 1 else 0))
pair f x y = do { a <- newCString x; b <- newCString y; f a b }
setPromptMarker = pair setMarker
styleDef = pair defineStyle

newtype CompletionEnv = Env Int
data Completion = Completion { replacement :: String, display :: String, help :: String } deriving (Eq,Show)
completionsFor prefix words = [Completion w "" "" | w <- words, isPrefixOf prefix w]

completeFileName (Env i) input sep roots extensions = do
  path <- newCString input
  dirs <- newCString (concat (intersperse ";" roots))
  exts <- newCString (concat (intersperse ";" extensions))
  filename i path (maybe 0 fromEnum sep) dirs exts

completeWord (Env i) input wordChar complete = do
  let valid = maybe (\c -> notElem c " \t\r\n,.;:/\\(){}[]") id wordChar
      prefix = reverse (takeWhile valid (reverse input))
  text <- newCString prefix
  send text (complete prefix)
  where
    send _ [] = return ()
    send text (Completion w d h:rest) = do
      word <- newCString w
      label <- newCString d
      explanation <- newCString h
      more <- addCandidate i text word label explanation
      if more == 0 then return () else send text rest

withCallback :: Maybe (String -> IO ()) -> (Int -> IO a) -> IO a
withCallback Nothing f = f 0
withCallback (Just fn) f = bracket (registerStringCallback fn) releaseStringCallback f

readlineExMaybe :: String -> Maybe (CompletionEnv -> String -> IO ()) -> Maybe (String -> Fmt) -> IO (Maybe String)
readlineExMaybe prompt complete paint =
  withCallback (fmap (\f s -> currentEnv >>= (\i -> f (Env i) s)) complete) $ \c ->
  withCallback (fmap (\f s -> newCString (f s) >>= highlight) paint) $ \h -> do
    p <- newCString prompt
    line <- readInput p c h
    ok <- releaseInput
    if ok == 0 then return Nothing else fmap Just (peekCString line)
