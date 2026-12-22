-- List streams with explicit commitment: only an empty failure admits a
-- second alternative. The immutable input includes the user's state, so
-- backtracking restores it along with the stream and position.
module Text.Parsec
  ( Parsec, SourceName, SourcePos, ParseError, errorPos, sourceName, sourceLine, sourceColumn
  , parse, runParser, try, (<|>), (<?>), label, unexpected, parserFail, parserZero
  , token, tokenPrim, getInput, setInput, getPosition, setPosition
  , getState, putState, setState, updateState, modifyState
  , lookAhead, notFollowedBy, eof, anyToken, choice, option, optionMaybe, optional
  , many, many1, skipMany, skipMany1, manyTill, count, sepBy, sepBy1, sepEndBy, sepEndBy1
  , endBy, endBy1, between, satisfy, anyChar, char, string, oneOf, noneOf
  , digit, hexDigit, lower, upper, alphaNum, letter, space, spaces, newline, tab
  ) where
import Text.Parsec.Pos
import Text.Parsec.Error
import Data.Char
import Control.Applicative (Alternative(..))
import Control.Monad (MonadPlus(..))

data Input s u = Input s !SourcePos u
data Reply s u a = Ok !Bool a !(Input s u) ParseError | Failed !Bool ParseError
newtype Parsec s u a = P (Input s u -> Reply s u a)
run (P p) s = p s
runParser p u name input = case run p (Input input (initialPos name) u) of
  Ok _ x _ _ -> Right x
  Failed _ err -> Left err
parse p = runParser p ()
posOf (Input _ pos _) = pos
success state x = Ok False x state (newErrorUnknown (posOf state))
parserZero = P (\s -> Failed False (newErrorUnknown (posOf s)))
parserFail msg = P (\s -> Failed False (newErrorMessage (Message msg) (posOf s)))
unexpected msg = P (\s -> Failed False (newErrorMessage (UnExpect msg) (posOf s)))

-- Carry an expectation from a previous successful empty parse, but never
-- overwrite a diagnostic from a parser that has consumed more input.
continue used err reply = case reply of
  Ok False x s next -> Ok used x s (mergeError err next)
  Failed False next -> Failed used (mergeError err next)
  _ -> reply
bind a k = P (\s -> case run a s of
  Failed used err -> Failed used err
  Ok used x next err -> continue used err (run (k x) next))
choose a b = P (\s -> case run a s of
  Failed False err -> continue False err (run b s)
  other -> other)

instance Functor (Parsec s u) where
  fmap f p = P (\s -> case run p s of
    Failed used err -> Failed used err
    Ok used x t err -> Ok used (f x) t err)
instance Applicative (Parsec s u) where
  pure a = P (\s -> success s a)
  f <*> x = bind f (\g -> fmap g x)
instance Monad (Parsec s u) where
  (>>=) = bind
instance MonadFail (Parsec s u) where
  fail = parserFail
instance Alternative (Parsec s u) where
  empty = parserZero
  (<|>) = choose
instance MonadPlus (Parsec s u) where
  mzero = parserZero
  mplus = choose

infix 0 <?>
p <?> text = label p text
label p text = P (\s -> case run p s of
  Failed False err -> Failed False (replaceExpected text err)
  Ok False x next err -> Ok False x next (if null (errorMessages err) then err else replaceExpected text err)
  reply -> reply)
try p = P (\s -> case run p s of { Failed _ err -> Failed False err; reply -> reply })
lookAhead p = P (\s -> case run p s of { Ok _ x _ _ -> success s x; Failed u e -> Failed u e })
notFollowedBy :: Show a => Parsec s u a -> Parsec s u ()
notFollowedBy p = P (\s -> case run p s of
  Ok True x next _ -> Failed False (newErrorMessage (UnExpect (show x)) (posOf next))
  _ -> success s ())

getInput = P (\s@(Input xs _ _) -> success s xs)
setInput xs = P (\(Input _ p u) -> success (Input xs p u) ())
getPosition = P (\s -> success s (posOf s))
setPosition pos = P (\(Input xs _ u) -> success (Input xs pos u) ())
getState = P (\s@(Input _ _ u) -> success s u)
putState u = P (\(Input xs p _) -> success (Input xs p u) ())
setState = putState
modifyState f = P (\(Input xs p u) -> success (Input xs p (f u)) ())
updateState = modifyState

tokenPrim render advance test = P (\(Input xs pos u) -> case xs of
  [] -> Failed False (newErrorMessage (SysUnExpect "") pos)
  x:rest -> case test x of
    Nothing -> Failed False (newErrorMessage (SysUnExpect (render x)) pos)
    Just a -> let next = advance pos x rest in Ok True a (Input rest next u) (newErrorUnknown next))
token render position = tokenPrim render (\_ x xs -> case xs of { [] -> position x; y:_ -> position y })
anyToken :: Show t => Parsec [t] u t
anyToken = tokenPrim show (\p _ _ -> p) Just
eof :: Show t => Parsec [t] u ()
eof = notFollowedBy anyToken <?> "end of input"

choice = foldr choose parserZero
option x p = choose p (P (\s -> success s x))
optionMaybe p = option Nothing (fmap Just p)
optional p = option () (fmap (const ()) p)
between left right p = bind left (\_ -> bind p (\x -> fmap (const x) right))

many p = P (\s -> loop s False [])
  where
    loop s used acc = case run p s of
      Ok True x next _ -> loop next True (x:acc)
      Ok False _ _ _ -> error "many: parser accepts empty input"
      Failed True err -> Failed True err
      Failed False err -> Ok used (reverse acc) s err
many1 p = bind p (\x -> fmap (x:) (many p))
skipMany p = fmap (const ()) (many p)
skipMany1 p = bind p (\_ -> skipMany p)
manyTill p end = choose (fmap (const []) end) (bind p (\x -> fmap (x:) (manyTill p end)))
count n p = if n <= 0 then P (\s -> success s []) else bind p (\x -> fmap (x:) (count (n-1) p))
sepBy p sep = option [] (sepBy1 p sep)
sepBy1 p sep = bind p (\x -> fmap (x:) (many (bind sep (const p))))
sepEndBy p sep = option [] (sepEndBy1 p sep)
sepEndBy1 p sep = bind p (\x -> fmap (x:) (option [] (bind sep (\_ -> sepEndBy p sep))))
endBy p sep = many (bind p (\x -> fmap (const x) sep))
endBy1 p sep = many1 (bind p (\x -> fmap (const x) sep))

satisfy :: (Char -> Bool) -> Parsec String u Char
satisfy pred = tokenPrim show (\pos c _ -> updatePosChar pos c) (\c -> if pred c then Just c else Nothing)
anyChar = satisfy (const True)
char c = satisfy (==c) <?> show c
string target = P (\(Input xs pos u) ->
  let scan used [] rest = let next = updatePosString pos target in Ok used target (Input rest next u) (newErrorUnknown next)
      scan used (c:cs) (x:rest) | c == x = scan True cs rest
      scan used _ rest = let found = if null rest then "" else show (head rest) in Failed used (ParseError pos [SysUnExpect found,Expect (show target)])
  in scan False target xs)
oneOf cs = satisfy (\x -> elem x cs)
noneOf cs = satisfy (\x -> notElem x cs)
digit = satisfy isDigit <?> "digit"
hexDigit = satisfy isHexDigit <?> "hexadecimal digit"
lower = satisfy isLower <?> "lowercase letter"
upper = satisfy isUpper <?> "uppercase letter"
alphaNum = satisfy isAlphaNum <?> "letter or digit"
letter = satisfy isLetter <?> "letter"
space = satisfy isSpace <?> "space"
spaces = skipMany space <?> "white space"
newline = char '\n' <?> "new-line"
tab = char '\t' <?> "tab"
