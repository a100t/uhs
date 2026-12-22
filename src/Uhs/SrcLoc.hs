-- Source locations and spans.

module Uhs.SrcLoc where

data Pos = Pos { posLine :: Int, posCol :: Int }

instance Show Pos where
  showsPrec _ (Pos l c) = shows l . showChar ':' . shows c

instance Eq Pos where
  Pos a b == Pos c d = a == c && b == d

instance Ord Pos where
  compare (Pos a b) (Pos c d) =
    if a /= c then compare a c else compare b d

data Span = Span { spanStart :: Pos, spanEnd :: Pos }

instance Show Span where
  showsPrec _ (Span s e) = shows s . showChar '-' . shows e

instance Eq Span where
  Span a _ == Span b _ = a == b

instance Ord Span where
  compare (Span a _) (Span b _) = compare a b

-- | Span covering two spans.
spanCat :: Span -> Span -> Span
spanCat (Span s _) (Span _ e) = Span s e
