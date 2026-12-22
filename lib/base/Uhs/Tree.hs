-- Persistent AVL tree, shared by ordered maps and sets. Keys and the
-- cached shape are strict; the map API chooses how strictly to store v.
module Uhs.Tree where

data Tree k v = Tip | Bin !Int !Int !k v !(Tree k v) !(Tree k v)

height Tip = 0
height (Bin h _ _ _ _ _) = h
count Tip = 0
count (Bin _ n _ _ _ _) = n

node k v l r = Bin (1 + max (height l) (height r)) (1 + count l + count r) k v l r

balance k v l r
  | height l > height r + 1 = rotateRight k v l r
  | height r > height l + 1 = rotateLeft k v l r
  | otherwise = node k v l r

rotateRight k v (Bin _ _ a x p q) r
  | height p >= height q = node a x p (node k v q r)
  | otherwise = case q of
      Bin _ _ b y s t -> node b y (node a x p s) (node k v t r)

rotateLeft k v l (Bin _ _ b y p q)
  | height q >= height p = node b y (node k v l p) q
  | otherwise = case p of
      Bin _ _ a x s t -> node a x (node k v l s) (node b y t q)

-- Unlike balance, join accepts arbitrary height differences. Descend the
-- taller spine until the new root fits, then rebalance on the way back.
join k v l r
  | height l > height r + 1 = case l of
      Bin _ _ a x p q -> balance a x p (join k v q r)
  | height r > height l + 1 = case r of
      Bin _ _ b y p q -> balance b y (join k v l p) q
  | otherwise = node k v l r

popMin (Bin _ _ k v Tip r) = (k,v,r)
popMin (Bin _ _ k v l r) = case popMin l of
  (a,x,t) -> (a,x,balance k v t r)

merge Tip r = r
merge l Tip = l
merge l r = case popMin r of
  (a,x,t) -> join a x l t

find cmp k Tip = seq k Nothing
find cmp k (Bin _ _ a x l r) = case cmp k a of
  EQ -> Just x
  LT -> find cmp k l
  GT -> find cmp k r

store strict k v l r = if strict then seq v (node k v l r) else node k v l r

put = putWith False
putWith strict cmp f k v Tip = store strict k v Tip Tip
putWith strict cmp f k v (Bin _ _ a x l r) = case cmp k a of
  EQ -> store strict k (f v x) l r
  LT -> balance a x (putWith strict cmp f k v l) r
  GT -> balance a x l (putWith strict cmp f k v r)

mapValues strict f Tip = Tip
mapValues strict f (Bin _ _ k v l r) =
  store strict k (f k v) (mapValues strict f l) (mapValues strict f r)

adjust strict cmp f k Tip = seq k Tip
adjust strict cmp f k (Bin h n a x l r) = case cmp k a of
  EQ -> store strict a (f x) l r
  LT -> Bin h n a x (adjust strict cmp f k l) r
  GT -> Bin h n a x l (adjust strict cmp f k r)

indexOf cmp k i Tip = seq k Nothing
indexOf cmp k i (Bin _ _ a _ l r) = case cmp k a of
  LT -> indexOf cmp k i l
  EQ -> Just (i + count l)
  GT -> indexOf cmp k (i + count l + 1) r

at i Tip = error "elemAt: index out of bounds"
at i (Bin _ _ k v l r) = case compare i (count l) of
  LT -> at i l
  EQ -> (k,v)
  GT -> at (i - count l - 1) r

remove cmp k Tip = seq k Tip
remove cmp k (Bin _ _ a x l r) = case cmp k a of
  EQ -> merge l r
  LT -> balance a x (remove cmp k l) r
  GT -> balance a x l (remove cmp k r)

keep p Tip = Tip
keep p (Bin _ _ k v l r) =
  let a = keep p l
      b = keep p r
  in if p k v then join k v a b else merge a b

foldRight f z Tip = z
foldRight f z (Bin _ _ k v l r) = foldRight f (f k v (foldRight f z r)) l

foldLeft f z Tip = z
foldLeft f z (Bin _ _ k v l r) =
  let acc = f (foldLeft f z l) k v
  in seq acc (foldLeft f acc r)

build step z [] = z
build step z (x:xs) = let next = step z x in seq next (build step next xs)
