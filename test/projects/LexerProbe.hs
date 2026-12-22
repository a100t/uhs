module LexerProbe where
import Common.Range
import Syntax.Lexer
import Syntax.Layout

describe (Lexeme r tok) = case tok of
  LexInt n _ -> "int:" ++ show n
  LexFloat n _ -> "float:" ++ show n
  LexString s -> "str:" ++ show s
  LexComment _ -> "comment"
  LexWhite _ -> "space"
  LexInsSemi -> ";"
  LexError s -> "error:" ++ s
  _ -> show tok

main = do
  let sample = "fun answer()\n  val x = 0x10000000000000000\n  x + 1_024\n"
      input = stringToBString sample
      source = Source "test.kk" input
      more = "/* one /* two */ three */ 12.5e-2 0x1.8p2 \"hello\\n\955\" r#\"raw\"#"
  print (map describe (lexSource False True id 1 source))
  print (map describe (lexer "test.kk" 1 (stringToBString more)))
  print (map (showCompactRange . getRange) (lexer "test.kk" 1 (stringToBString "foo 99")))
