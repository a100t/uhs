module Text.Parsec.Pos where
type SourceName = String
type Line = Int
type Column = Int
data SourcePos = Pos !SourceName !Line !Column deriving (Eq,Ord)

newPos = Pos
initialPos name = Pos name 1 1
sourceName (Pos n _ _) = n
sourceLine (Pos _ l _) = l
sourceColumn (Pos _ _ c) = c
setSourceName (Pos _ l c) n = Pos n l c
setSourceLine (Pos n _ c) l = Pos n l c
setSourceColumn (Pos n l _) c = Pos n l c
incSourceLine (Pos n l c) d = Pos n (l+d) c
incSourceColumn (Pos n l c) d = Pos n l (c+d)
updatePosChar (Pos n l c) ch = case ch of
  '\n' -> Pos n (l+1) 1
  '\t' -> Pos n l (c + 8 - mod (c-1) 8)
  _ -> Pos n l (c+1)
updatePosString :: SourcePos -> String -> SourcePos
updatePosString = foldl' updatePosChar
instance Show SourcePos where
  show (Pos n l c) = (if null n then "" else show n ++ " ") ++ "(line " ++ show l ++ ", column " ++ show c ++ ")"
