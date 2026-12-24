{-# LANGUAGE NoImplicitPrelude, OverloadedStrings, LambdaCase, ScopedTypeVariables #-}
-- | Haskell's base for the browser, as far as pages need it. map' here is the map of the Prelude there: the name without
-- the ' at its end. An instance for Int' is the one for Int. Everything is as lazy as in the Report.
module LynRt.Base where

import Data.Char (Char)
import Data.Foldable (Foldable (..))
import Data.Functor.Identity
import Data.List.NonEmpty (NonEmpty (..))
import Data.Monoid
import GHC.Float (Floating (..))
import Data.Ratio hiding ((%))
import GHC.Real (Ratio (..))
import Data.Semigroup (Semigroup (..))
import Data.String (IsString (..))
import Control.Monad.IO.Class
import Control.Monad (MonadPlus (..))
import Control.Applicative (Alternative (..))
import Data.Text (Text)
import GHC.Stack (HasCallStack)
import Data.Int (Int64)
import LynRt.Js
import Prelude hiding (Floating (..), (.), ($), ($!), (&&), (||), (++), (!!), (<$>), (=<<), (^), (^^), (%))

infixr 9 .
infixr 0 $, $!
infixr 3 &&
infixr 2 ||
infixr 5 ++
infixl 9 !!
infixl 4 <$>
infixr 1 =<<
infixr 8 ^, ^^

-- functions
(.) :: (b -> c) -> (a -> b) -> a -> c
(.) f g x = f (g x)
($), ($!) :: (a -> b) -> a -> b
f $ x = f x
f $! x = x `seq` f x
id' :: a -> a
id' x = x
const' :: a -> b -> a
const' x _ = x
flip' :: (a -> b -> c) -> b -> a -> c
flip' f x y = f y x
(&&), (||) :: Bool -> Bool -> Bool
a && b = if a then b else False
a || b = if a then True else b
not' :: Bool -> Bool
not' a = if a then False else True
otherwise' :: Bool
otherwise' = True
bool' :: a -> a -> Bool -> a
bool' f t b = if b then t else f
fst' :: (a, b) -> a
fst' (a, _) = a
snd' :: (a, b) -> b
snd' (_, b) = b
swap' :: (a, b) -> (b, a)
swap' (a, b) = (b, a)
curry' :: ((a, b) -> c) -> a -> b -> c
curry' f a b = f (a, b)
uncurry' :: (a -> b -> c) -> (a, b) -> c
uncurry' f p = f (fst p) (snd p)
on' :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on' op f a b = f a `op` f b
fix' :: (a -> a) -> a
fix' f = let x = f x in x
until' :: (a -> Bool) -> (a -> a) -> a -> a
until' p f x = if p x then x else until' p f (f x)
asTypeOf' :: a -> a -> a
asTypeOf' = const
error' :: HasCallStack => [Char] -> a
error' s = failJ s
errorWithoutStackTrace' :: [Char] -> a
errorWithoutStackTrace' s = failJ s
undefined' :: HasCallStack => a
undefined' = failJ "undefined"
comparing' :: Ord b => (a -> b) -> a -> a -> Ordering
comparing' f a b = compare (f a) (f b)
clamp' :: Ord a => (a, a) -> a -> a
clamp' (lo, hi) a = min hi (max a lo)

-- Maybe, Either
maybe' :: b -> (a -> b) -> Maybe a -> b
maybe' n f = \case { Nothing -> n; Just a -> f a }
fromMaybe' :: a -> Maybe a -> a
fromMaybe' d = \case { Nothing -> d; Just a -> a }
fromJust' :: HasCallStack => Maybe a -> a
fromJust' = \case { Nothing -> failJ "Maybe.fromJust: Nothing"; Just a -> a }
isJust', isNothing' :: Maybe a -> Bool
isJust' = \case { Nothing -> False; _ -> True }
isNothing' = \case { Nothing -> True; _ -> False }
catMaybes' :: [Maybe a] -> [a]
catMaybes' l = [ a | Just a <- l ]
mapMaybe' :: (a -> Maybe b) -> [a] -> [b]
mapMaybe' f = \case { [] -> []; a : r -> case f a of { Nothing -> mapMaybe' f r; Just b -> b : mapMaybe' f r } }
listToMaybe' :: [a] -> Maybe a
listToMaybe' = \case { [] -> Nothing; a : _ -> Just a }
maybeToList' :: Maybe a -> [a]
maybeToList' = \case { Nothing -> []; Just a -> [a] }
either' :: (a -> c) -> (b -> c) -> Either a b -> c
either' f g = \case { Left a -> f a; Right b -> g b }
lefts' :: [Either a b] -> [a]
lefts' l = [ a | Left a <- l ]
rights' :: [Either a b] -> [b]
rights' l = [ a | Right a <- l ]
partitionEithers' :: [Either a b] -> ([a], [b])
partitionEithers' l = (lefts l, rights l) where { lefts x = [ a | Left a <- x ]; rights x = [ a | Right a <- x ] }
isLeft', isRight' :: Either a b -> Bool
isLeft' = \case { Left _ -> True; _ -> False }
isRight' = \case { Left _ -> False; _ -> True }
fromLeft' :: a -> Either a b -> a
fromLeft' d = \case { Left a -> a; _ -> d }
fromRight' :: b -> Either a b -> b
fromRight' d = \case { Right a -> a; _ -> d }

-- lists
map' :: (a -> b) -> [a] -> [b]
map' f = \case { [] -> []; x : r -> f x : map' f r }
(++) :: [a] -> [a] -> [a]
a ++ b = case a of { [] -> b; x : r -> x : (r ++ b) }
filter' :: (a -> Bool) -> [a] -> [a]
filter' p = \case { [] -> []; x : r -> if p x then x : filter' p r else filter' p r }
head' :: HasCallStack => [a] -> a
head' = \case { x : _ -> x; [] -> failJ "Prelude.head: empty list" }
last' :: HasCallStack => [a] -> a
last' = \case { [] -> failJ "Prelude.last: empty list"; x : r -> go x r } where go x = \case { [] -> x; y : r -> go y r }
tail' :: HasCallStack => [a] -> [a]
tail' = \case { _ : r -> r; [] -> failJ "Prelude.tail: empty list" }
init' :: HasCallStack => [a] -> [a]
init' = \case { [] -> failJ "Prelude.init: empty list"; x : r -> go x r } where go x = \case { [] -> []; y : r -> x : go y r }
uncons' :: [a] -> Maybe (a, [a])
uncons' = \case { [] -> Nothing; x : r -> Just (x, r) }
unsnoc' :: [a] -> Maybe ([a], a)
unsnoc' = \case { [] -> Nothing; l -> Just (init l, last l) }
singleton' :: a -> [a]
singleton' x = [x]
(!!) :: HasCallStack => [a] -> Int -> a
l !! n | n < 0 = failJ "Prelude.!!: negative index"
       | otherwise = go l n
  where go = \cases { [] _ -> failJ "Prelude.!!: index too large"; (x : r) i -> if i == 0 then x else go r (i - 1) }
infixl 9 !?
(!?) :: [a] -> Int -> Maybe a
l !? n | n < 0 = Nothing
       | otherwise = go l n
  where go = \cases { [] _ -> Nothing; (x : r) i -> if i == 0 then Just x else go r (i - 1) }
reverse' :: [a] -> [a]
reverse' = go [] where go acc = \case { [] -> acc; x : r -> go (x : acc) r }
list_foldr' :: (a -> b -> b) -> b -> [a] -> b
list_foldr' f z = go where go = \case { [] -> z; x : r -> f x (go r) }
list_length' :: [a] -> Int
list_length' = go 0 where { go :: Int -> [a] -> Int; go n l = n `seq` case l of { [] -> n; _ : r -> go (n + 1) r } }
listFoldl :: (b -> a -> b) -> b -> [a] -> b
listFoldl f z = \case { [] -> z; x : r -> let y = f z x in y `seq` listFoldl f y r }
listFoldlLazy :: (b -> a -> b) -> b -> [a] -> b
listFoldlLazy f z = \case { [] -> z; x : r -> listFoldlLazy f (f z x) r }
scanl' :: (b -> a -> b) -> b -> [a] -> [b]
scanl' f q l = q : case l of { [] -> []; x : r -> scanl' f (f q x) r }
scanl1' :: (a -> a -> a) -> [a] -> [a]
scanl1' f = \case { [] -> []; x : r -> scanl f x r }
scanr' :: (a -> b -> b) -> b -> [a] -> [b]
scanr' f q = \case { [] -> [q]; x : r -> let qs = scanr' f q r in f x (head qs) : qs }
scanr1' :: (a -> a -> a) -> [a] -> [a]
scanr1' f = \case { [] -> []; [x] -> [x]; x : r -> let qs = scanr1' f r in f x (head qs) : qs }
iterate' :: (a -> a) -> a -> [a]
iterate' f x = x : iterate' f (f x)
repeat' :: a -> [a]
repeat' x = let l = x : l in l
replicate' :: Int -> a -> [a]
replicate' n x = if n <= 0 then [] else x : replicate' (n - 1) x
cycle' :: HasCallStack => [a] -> [a]
cycle' = \case { [] -> failJ "Prelude.cycle: empty list"; l -> let r = l ++ r in r }
take', drop' :: Int -> [a] -> [a]
take' n l = if n <= 0 then [] else case l of { [] -> []; x : r -> x : take' (n - 1) r }
drop' n l = if n <= 0 then l else case l of { [] -> []; _ : r -> drop' (n - 1) r }
splitAt' :: Int -> [a] -> ([a], [a])
splitAt' n l = (take n l, drop n l)
takeWhile', dropWhile', dropWhileEnd' :: (a -> Bool) -> [a] -> [a]
takeWhile' p = \case { [] -> []; x : r -> if p x then x : takeWhile' p r else [] }
dropWhile' p l = case l of { [] -> []; x : r -> if p x then dropWhile' p r else l }
dropWhileEnd' p = list_foldr' (\x r -> if p x && null r then [] else x : r) []
span', break', partition' :: (a -> Bool) -> [a] -> ([a], [a])
span' p l = case l of { [] -> ([], []); x : r -> if p x then let (a, b) = span' p r in (x : a, b) else ([], l) }
break' p = span (not . p)
partition' p l = (filter p l, filter (not . p) l)
stripPrefix' :: Eq a => [a] -> [a] -> Maybe [a]
stripPrefix' = \cases { [] b -> Just b; (x : a) (y : b) | x == y -> stripPrefix' a b; _ _ -> Nothing }
isPrefixOf', isSuffixOf', isInfixOf', isSubsequenceOf' :: Eq a => [a] -> [a] -> Bool
isPrefixOf' = \cases { [] _ -> True; _ [] -> False; (x : a) (y : b) -> x == y && isPrefixOf' a b }
isSuffixOf' a b = isPrefixOf' (reverse a) (reverse b)
isInfixOf' a b = or (map (isPrefixOf' a) (tails' b))
isSubsequenceOf' = \cases { [] _ -> True; _ [] -> False; a@(x : r) (y : b) -> if x == y then isSubsequenceOf' r b else isSubsequenceOf' a b }
lookup' :: Eq a => a -> [(a, b)] -> Maybe b
lookup' k = \case { [] -> Nothing; (a, b) : r -> if k == a then Just b else lookup' k r }
elemIndex' :: Eq a => a -> [a] -> Maybe Int
elemIndex' x = findIndex' (x ==)
elemIndices' :: Eq a => a -> [a] -> [Int]
elemIndices' x = findIndices' (x ==)
findIndex' :: (a -> Bool) -> [a] -> Maybe Int
findIndex' p l = listToMaybe' (findIndices' p l)
findIndices' :: (a -> Bool) -> [a] -> [Int]
findIndices' p l = [ i | (x, i) <- zip l [0 ..], p x ]
zip' :: [a] -> [b] -> [(a, b)]
zip' = \cases { (a : r) (b : s) -> (a, b) : zip' r s; _ _ -> [] }
zip3' :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3' = \cases { (a : r) (b : s) (c : t) -> (a, b, c) : zip3' r s t; _ _ _ -> [] }
zipWith' :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith' f = \cases { (a : r) (b : s) -> f a b : zipWith' f r s; _ _ -> [] }
zipWith3' :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3' f = \cases { (a : r) (b : s) (c : t) -> f a b c : zipWith3' f r s t; _ _ _ -> [] }
unzip' :: [(a, b)] -> ([a], [b])
unzip' l = (map fst l, map snd l)
unzip3' :: [(a, b, c)] -> ([a], [b], [c])
unzip3' l = ([ a | (a, _, _) <- l ], [ b | (_, b, _) <- l ], [ c | (_, _, c) <- l ])
lines', words' :: String -> [String]
lines' s = if null s then [] else let (l, r) = break (== '\n') s in l : (case r of { [] -> []; _ : t -> lines' t })
words' s = case dropWhile isSpace' s of { "" -> []; t -> let (w, r) = break isSpace' t in w : words' r }
unlines', unwords' :: [String] -> String
unlines' = concatMap (++ "\n")
unwords' = intercalate' " "
intersperse' :: a -> [a] -> [a]
intersperse' s = \case { [] -> []; x : r -> x : go r } where go = \case { [] -> []; x : r -> s : x : go r }
intercalate' :: [a] -> [[a]] -> [a]
intercalate' s l = concat (intersperse' s l)
transpose' :: [[a]] -> [[a]]
transpose' = \case { [] -> []; [] : r -> transpose' r; (x : xs) : r -> (x : [ h | h : _ <- r ]) : transpose' (xs : [ t | _ : t <- r ]) }
subsequences' :: [a] -> [[a]]
subsequences' l = [] : go l where go = \case { [] -> []; x : r -> [x] : foldr (\y s -> y : (x : y) : s) [] (go r) }
permutations' :: [a] -> [[a]]
permutations' xs0 = xs0 : perms xs0 []
  where perms = \cases
          [] _ -> []
          (t : ts) is -> foldr (interleave t ts) (perms ts (t : is)) (permutations' is)
        interleave t ts xs r = let (_, zs) = go id xs r in zs
          where go _ [] q = (ts, q)
                go f (y : ys) q = let (us, zs) = go (f . (y :)) ys q in (y : us, f (t : y : us) : zs)
tails', inits' :: [a] -> [[a]]
tails' l = l : case l of { [] -> []; _ : r -> tails' r }
inits' l = [] : case l of { [] -> []; x : r -> map (x :) (inits' r) }
nub' :: Eq a => [a] -> [a]
nub' = nubBy' (==)
nubBy' :: (a -> a -> Bool) -> [a] -> [a]
nubBy' eq = go [] where { go _ [] = []; go seen (x : r) = if any (`eq` x) seen then go seen r else x : go (x : seen) r }
delete' :: Eq a => a -> [a] -> [a]
delete' = deleteBy' (==)
deleteBy' :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy' eq x = \case { [] -> []; y : r -> if x `eq` y then r else y : deleteBy' eq x r }
insert' :: Ord a => a -> [a] -> [a]
insert' = insertBy' compare
insertBy' :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertBy' cmp x l = case l of { [] -> [x]; y : r -> case cmp x y of { GT -> y : insertBy' cmp x r; _ -> x : l } }
infix 5 \\
(\\) :: Eq a => [a] -> [a] -> [a]
a \\ b = foldl (flip delete') a b
union', intersect' :: Eq a => [a] -> [a] -> [a]
union' a b = a ++ foldl (flip delete') (nub' b) a
intersect' a b = [ x | x <- a, any (x ==) b ]
sort' :: Ord a => [a] -> [a]
sort' = sortBy' compare
sortOn' :: Ord b => (a -> b) -> [a] -> [a]
sortOn' f l = map snd (sortBy' (comparing' fst) (map (\x -> let y = f x in y `seq` (y, x)) l))
sortBy' :: (a -> a -> Ordering) -> [a] -> [a]
sortBy' cmp = mergeAll . map (: [])
  where mergeAll = \case { [] -> []; [x] -> x; l -> mergeAll (pairs l) }
        pairs = \case { a : b : r -> merge a b : pairs r; l -> l }
        merge as@(a : r) bs@(b : s) = case cmp a b of { GT -> b : merge as s; _ -> a : merge r bs }
        merge [] bs = bs
        merge as [] = as
group' :: Eq a => [a] -> [[a]]
group' = groupBy' (==)
groupBy' :: (a -> a -> Bool) -> [a] -> [[a]]
groupBy' eq = \case { [] -> []; x : r -> let (a, b) = span (eq x) r in (x : a) : groupBy' eq b }
unfoldr' :: (b -> Maybe (a, b)) -> b -> [a]
unfoldr' f b = case f b of { Nothing -> []; Just (a, c) -> a : unfoldr' f c }
genericLength' :: Num i => [a] -> i
genericLength' = \case { [] -> 0; _ : r -> 1 + genericLength' r }
maximumBy', minimumBy' :: Foldable t => (a -> a -> Ordering) -> t a -> a
maximumBy' cmp = foldl1 (\a b -> case cmp a b of { GT -> a; _ -> b })
minimumBy' cmp = foldl1 (\a b -> case cmp a b of { GT -> b; _ -> a })

-- Foldable, Traversable, Monad
newtype List' a = List' [a]
instance Eq a => Eq (List' a) where
  List' a == List' b = go a b where { go [] [] = True; go (x : r) (y : s) = x == y && go r s; go _ _ = False }
  a /= b = not (a == b)
instance Ord a => Ord (List' a) where
  compare (List' a) (List' b) = go a b where { go [] [] = EQ; go [] _ = LT; go _ [] = GT; go (x : r) (y : s) = case compare x y of { EQ -> go r s; o -> o } }
instance Show a => Show (List' a) where showsPrec _ (List' l) = showList l
instance Functor List' where fmap f (List' l) = List' (map f l)
instance Applicative List' where { pure x = List' [x]; List' fs <*> List' xs = List' [ f x | f <- fs, x <- xs ]; liftA2 f (List' a) (List' b) = List' [ f x y | x <- a, y <- b ]; List' a *> List' b = List' [ y | _ <- a, y <- b ] }
instance Monad List' where List' l >>= k = List' (concatMap (\x -> let List' r = k x in r) l)
instance MonadFail List' where fail _ = List' []
instance Alternative List' where { empty = List' []; List' a <|> List' b = List' (a ++ b) }
instance MonadPlus List'
instance Semigroup (List' a) where List' a <> List' b = List' (a ++ b)
instance Monoid (List' a) where { mempty = List' []; mconcat l = List' (concat [ x | List' x <- l ]) }
instance Foldable List' where
  foldr f z (List' l) = list_foldr' f z l
  foldl' f z (List' l) = listFoldl f z l
  foldl f z (List' l) = listFoldlLazy f z l
  foldMap f (List' l) = mconcat (map f l)
  toList (List' l) = l
  length (List' l) = list_length' l
  null (List' l) = case l of { [] -> True; _ -> False }
  elem x (List' l) = go l where go = \case { [] -> False; y : r -> x == y || go r }
  sum (List' l) = listFoldl (+) 0 l
  product (List' l) = listFoldl (*) 1 l
instance Traversable List' where traverse f (List' l) = fmap List' (list_foldr' (\x r -> liftA2 (:) (f x) r) (pure []) l)

dm'foldr :: Foldable t => (a -> b -> b) -> b -> t a -> b
dm'foldr f z t = appEndo (foldMap (\x -> Endo (f x)) t) z
dm'foldMap :: (Foldable t, Monoid m) => (a -> m) -> t a -> m
dm'foldMap f = foldr (\x r -> f x <> r) mempty
dm'foldMapS, dm'foldMap'' :: (Foldable t, Monoid m) => (a -> m) -> t a -> m
dm'foldMapS f = foldr (\x r -> f x <> r) mempty
dm'foldMap'' f = foldl' (\r x -> r <> f x) mempty
dm'fold :: (Foldable t, Monoid m) => t m -> m
dm'fold = foldMap id
dm'foldl, dm'foldl' :: Foldable t => (b -> a -> b) -> b -> t a -> b
dm'foldl f z t = listFoldlLazy f z (toList t)
dm'foldl' f z t = listFoldl f z (toList t)
dm'foldr' :: Foldable t => (a -> b -> b) -> b -> t a -> b
dm'foldr' f z t = list_foldr' f z (toList t)
dm'foldr1, dm'foldl1 :: Foldable t => (a -> a -> a) -> t a -> a
dm'foldr1 f t = go (toList t) where go = \case { [] -> failJ "foldr1: empty structure"; [x] -> x; x : r -> f x (go r) }
dm'foldl1 f t = case toList t of { [] -> failJ "foldl1: empty structure"; x : r -> listFoldlLazy f x r }
dm'toList :: Foldable t => t a -> [a]
dm'toList = foldr (:) []
dm'null :: Foldable t => t a -> Bool
dm'null = foldr (\_ _ -> False) True
dm'length :: Foldable t => t a -> Int
dm'length t = list_length' (toList t)
dm'elem :: (Foldable t, Eq a) => a -> t a -> Bool
dm'elem x t = any (== x) t
dm'maximum, dm'minimum :: (Foldable t, Ord a) => t a -> a
dm'maximum t = case toList t of { [] -> failJ "maximum: empty structure"; x : r -> listFoldl max x r }
dm'minimum t = case toList t of { [] -> failJ "minimum: empty structure"; x : r -> listFoldl min x r }
dm'sum, dm'product :: (Foldable t, Num a) => t a -> a
dm'sum t = listFoldl (+) 0 (toList t)
dm'product t = listFoldl (*) 1 (toList t)
and', or' :: Foldable t => t Bool -> Bool
and' = foldr (&&) True
or' = foldr (||) False
any', all' :: Foldable t => (a -> Bool) -> t a -> Bool
any' p = foldr (\x r -> p x || r) False
all' p = foldr (\x r -> p x && r) True
concat' :: Foldable t => t [a] -> [a]
concat' = foldr (++) []
concatMap' :: Foldable t => (a -> [b]) -> t a -> [b]
concatMap' f = foldr (\x r -> f x ++ r) []
notElem' :: (Foldable t, Eq a) => a -> t a -> Bool
notElem' x t = not (elem x t)
find' :: Foldable t => (a -> Bool) -> t a -> Maybe a
find' p = foldr (\x r -> if p x then Just x else r) Nothing
mapM_' :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_' f = foldr (\x r -> f x >> r) (return ())
traverse_' :: (Foldable t, Applicative m) => (a -> m b) -> t a -> m ()
traverse_' f = foldr (\x r -> f x *> r) (pure ())
forM_' :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
for_' :: (Foldable t, Applicative m) => t a -> (a -> m b) -> m ()
forM_' t f = mapM_' f t
for_' t f = traverse_' f t
sequence_' :: (Foldable t, Monad m) => t (m a) -> m ()
sequenceA_' :: (Foldable t, Applicative m) => t (m a) -> m ()
sequence_' = foldr (>>) (return ())
sequenceA_' = foldr (*>) (pure ())
foldM' :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM' f z t = go z (toList t) where go a = \case { [] -> return a; x : r -> f a x >>= \b -> go b r }
foldM_' :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_' f z t = foldM' f z t >> return ()
for' :: (Traversable t, Applicative m) => t a -> (a -> m b) -> m (t b)
forM' :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM' t f = mapM f t
for' t f = traverse f t
dm'sequenceA :: (Traversable t, Applicative f) => t (f a) -> f (t a)
dm'sequenceA = traverse id
dm'traverse :: (Traversable t, Applicative f) => (a -> f b) -> t a -> f (t b)
dm'traverse f t = sequenceA (fmap f t)
dm'mapM :: (Traversable t, Monad m) => (a -> m b) -> t a -> m (t b)
dm'mapM = traverse
dm'sequence :: (Traversable t, Monad m) => t (m a) -> m (t a)
dm'sequence = traverse id
when', unless' :: Applicative f => Bool -> f () -> f ()
when' c a = if c then a else pure ()
unless' c a = if c then pure () else a
void', ignoreF :: Functor f => f a -> f ()
void' = fmap (const ())
ignoreF = void'
join' :: Monad m => m (m a) -> m a
join' m = m >>= id
infixl 1 &, <&>
(&) :: a -> (a -> b) -> b
x & f = f x
(<&>) :: Functor f => f a -> (a -> b) -> f b
m <&> f = fmap f m
(<$>) :: Functor f => (a -> b) -> f a -> f b
f <$> m = fmap f m
infixl 4 $>
($>) :: Functor f => f a -> b -> f b
m $> b = fmap (const b) m
(=<<) :: Monad m => (a -> m b) -> m a -> m b
f =<< m = m >>= f
infixr 1 >=>, <=<
(>=>) :: Monad m => (a -> m b) -> (b -> m c) -> a -> m c
(f >=> g) x = f x >>= g
(<=<) :: Monad m => (b -> m c) -> (a -> m b) -> a -> m c
(g <=< f) x = f x >>= g
liftM' :: Monad f => (a -> b) -> f a -> f b
liftA' :: Applicative f => (a -> b) -> f a -> f b
liftM' = fmap
liftA' = fmap
liftM2' :: Monad f => (a -> b -> c) -> f a -> f b -> f c
liftA2' :: Applicative f => (a -> b -> c) -> f a -> f b -> f c
liftM2' = liftA2
liftA2' = liftA2
ap' :: Monad m => m (a -> b) -> m a -> m b
ap' mf mx = mf >>= \f -> mx >>= \x -> return (f x)
filterM' :: Applicative m => (a -> m Bool) -> [a] -> m [a]
filterM' p = list_foldr' (\x -> liftA2 (\ok -> if ok then (x :) else id) (p x)) (pure [])
zipWithM' :: Applicative m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM' f a b = sequenceA (zipWith f a b)
zipWithM_' :: Applicative m => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_' f a b = sequenceA_' (zipWith f a b)
replicateM' :: Applicative m => Int -> m a -> m [a]
replicateM' n a = if n <= 0 then pure [] else liftA2 (:) a (replicateM' (n - 1) a)
replicateM_' :: Applicative m => Int -> m a -> m ()
replicateM_' n a = if n <= 0 then pure () else a *> replicateM_' (n - 1) a
forever' :: Applicative m => m a -> m b
forever' a = a *> forever' a
guard' :: Alternative f => Bool -> f ()
guard' c = if c then pure () else empty
mapAndUnzipM' :: Applicative m => (a -> m (b, c)) -> [a] -> m ([b], [c])
mapAndUnzipM' f l = fmap unzip (traverse f l)
mapAccumL', mapAccumR' :: Traversable t => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumL' f s0 t = let StL g = traverse (\a -> StL (\s -> f s a)) t in g s0
mapAccumR' f s0 t = let StR g = traverse (\a -> StR (\s -> f s a)) t in g s0
newtype StL s a = StL (s -> (s, a))
instance Functor (StL s) where fmap f (StL g) = StL (\s -> let (s1, a) = g s in (s1, f a))
instance Applicative (StL s) where { pure a = StL (\s -> (s, a)); StL f <*> StL g = StL (\s -> let { (s1, h) = f s; (s2, a) = g s1 } in (s2, h a)); liftA2 f (StL a) (StL b) = StL (\s -> let { (s1, x) = a s; (s2, y) = b s1 } in (s2, f x y)) }
newtype StR s a = StR (s -> (s, a))
instance Functor (StR s) where fmap f (StR g) = StR (\s -> let (s1, a) = g s in (s1, f a))
instance Applicative (StR s) where { pure a = StR (\s -> (s, a)); StR f <*> StR g = StR (\s -> let { (s1, a) = g s; (s2, h) = f s1 } in (s2, h a)); liftA2 f (StR a) (StR b) = StR (\s -> let { (s1, y) = b s; (s2, x) = a s1 } in (s2, f x y)) }

dm'replace :: Functor f => a -> f b -> f a
dm'replace a = fmap (const a)
dm'ap :: Applicative f => f (a -> b) -> f a -> f b
dm'ap = liftA2 id
dm'liftA2 :: Applicative f => (a -> b -> c) -> f a -> f b -> f c
dm'liftA2 f a b = fmap f a <*> b
dm'right :: Applicative f => f a -> f b -> f b
dm'right a b = fmap (\_ x -> x) a <*> b
dm'left :: Applicative f => f a -> f b -> f a
dm'left a b = liftA2 const a b
dm'then :: Monad m => m a -> m b -> m b
dm'then a b = a >>= \_ -> b
dm'return :: Monad m => a -> m a
dm'return = pure
dm'sconcat :: Semigroup a => NonEmpty a -> a
dm'sconcat (a :| l) = go a l where go x = \case { [] -> x; y : r -> x <> go y r }
dm'stimes :: (Integral b, Semigroup a) => b -> a -> a
dm'stimes n a = if n <= 1 then a else a <> stimes (n - 1) a
dm'mappend :: Monoid a => a -> a -> a
dm'mappend = (<>)
dm'mconcat :: Monoid a => [a] -> a
dm'mconcat = list_foldr' (<>) mempty
dm'mempty :: Monoid a => a
dm'mempty = mconcat []
dm'some, dm'many :: Alternative f => f a -> f [a]
dm'some v = liftA2 (:) v (many v)
dm'many v = some v <|> pure []
dm'mzero :: MonadPlus m => m a
dm'mzero = empty
dm'mplus :: MonadPlus m => m a -> m a -> m a
dm'mplus = (<|>)

newtype MaybeM a = MaybeM (Maybe a)
applicativeMaybe :: Maybe (a -> b) -> Maybe a -> Maybe b
applicativeMaybe (Just f) (Just a) = Just (f a)
applicativeMaybe _ _ = Nothing
newtype Fun' r a = Fun' (r -> a)
instance Functor (Fun' r) where fmap f (Fun' g) = Fun' (\r -> f (g r))
instance Applicative (Fun' r) where { pure a = Fun' (\_ -> a); Fun' f <*> Fun' g = Fun' (\r -> f r (g r)) }
instance Monad (Fun' r) where Fun' f >>= k = Fun' (\r -> let Fun' g = k (f r) in g r)
instance Semigroup a => Semigroup (Fun' r a) where Fun' f <> Fun' g = Fun' (\r -> f r <> g r)
instance Monoid a => Monoid (Fun' r a) where mempty = Fun' (\_ -> mempty)
newtype IO' a = IO' (IO a)
instance Functor IO' where fmap f (IO' a) = IO' (bindIO a (\x -> pureIO (f x)))
instance Applicative IO' where { pure a = IO' (pureIO a); IO' f <*> IO' a = IO' (bindIO f (\g -> bindIO a (\x -> pureIO (g x)))); IO' a *> IO' b = IO' (bindIO a (\_ -> b)); liftA2 f (IO' a) (IO' b) = IO' (bindIO a (\x -> bindIO b (\y -> pureIO (f x y)))) }
instance Monad IO' where { IO' a >>= k = IO' (bindIO a (\x -> let IO' b = k x in b)); IO' a >> IO' b = IO' (bindIO a (\_ -> b)) }
instance MonadFail IO' where fail s = IO' (failJ s)
instance MonadIO IO' where liftIO a = IO' a

-- Eq, Ord
dm'eq, dm'ne :: Eq a => a -> a -> Bool
dm'eq a b = not (a /= b)
dm'ne a b = not (a == b)
dm'compare :: Ord a => a -> a -> Ordering
dm'compare a b = if a == b then EQ else if a <= b then LT else GT
dm'lt, dm'le, dm'gt, dm'ge :: Ord a => a -> a -> Bool
dm'lt a b = case compare a b of { LT -> True; _ -> False }
dm'le a b = case compare a b of { GT -> False; _ -> True }
dm'gt a b = case compare a b of { GT -> True; _ -> False }
dm'ge a b = case compare a b of { LT -> False; _ -> True }
dm'max, dm'min :: Ord a => a -> a -> a
dm'max a b = if a <= b then b else a
dm'min a b = if a <= b then a else b
cmp3 :: a -> a -> Ordering
cmp3 a b = if less a b then LT else if same a b then EQ else GT

newtype Int' = Int' Int
instance Eq Int' where { Int' a == Int' b = same a b; Int' a /= Int' b = not (same a b) }
instance Ord Int' where { compare (Int' a) (Int' b) = cmp3 a b; Int' a < Int' b = less a b; Int' a <= Int' b = lessEq a b; Int' a > Int' b = less b a; Int' a >= Int' b = lessEq b a }

newtype Integer' = Integer' Integer
instance Eq Integer' where { Integer' a == Integer' b = same a b; Integer' a /= Integer' b = not (same a b) }
instance Ord Integer' where { compare (Integer' a) (Integer' b) = cmp3 a b; Integer' a < Integer' b = less a b; Integer' a <= Integer' b = lessEq a b; Integer' a > Integer' b = less b a; Integer' a >= Integer' b = lessEq b a }

newtype Double' = Double' Double
instance Eq Double' where { Double' a == Double' b = same a b; Double' a /= Double' b = not (same a b) }
instance Ord Double' where { compare (Double' a) (Double' b) = cmp3 a b; Double' a < Double' b = less a b; Double' a <= Double' b = lessEq a b; Double' a > Double' b = less b a; Double' a >= Double' b = lessEq b a }

newtype Char' = Char' Char
instance Eq Char' where { Char' a == Char' b = same a b; Char' a /= Char' b = not (same a b) }
instance Ord Char' where { compare (Char' a) (Char' b) = cmp3 a b; Char' a < Char' b = less a b; Char' a <= Char' b = lessEq a b; Char' a > Char' b = less b a; Char' a >= Char' b = lessEq b a }

newtype Bool' = Bool' Bool
instance Eq Bool' where { Bool' a == Bool' b = same a b; Bool' a /= Bool' b = not (same a b) }
instance Ord Bool' where { compare (Bool' a) (Bool' b) = cmp3 a b; Bool' a < Bool' b = less a b; Bool' a <= Bool' b = lessEq a b; Bool' a > Bool' b = less b a; Bool' a >= Bool' b = lessEq b a }

newtype Int64' = Int64' Int64
instance Eq Int64' where { Int64' a == Int64' b = same a b; Int64' a /= Int64' b = not (same a b) }
instance Ord Int64' where { compare (Int64' a) (Int64' b) = cmp3 a b; Int64' a < Int64' b = less a b; Int64' a <= Int64' b = lessEq a b; Int64' a > Int64' b = less b a; Int64' a >= Int64' b = lessEq b a }

newtype Word' = Word' Word
newtype Float' = Float' Float
newtype Text' = Text' Text
instance Eq Text' where Text' a == Text' b = sameText a b
instance Ord Text' where { compare (Text' a) (Text' b) = if sameText a b then EQ else if lessText a b then LT else GT; Text' a < Text' b = lessText a b; Text' a <= Text' b = not (lessText b a); Text' a > Text' b = lessText b a; Text' a >= Text' b = not (lessText a b) }

-- numbers
instance Num Int' where { Int' a + Int' b = Int' (addInt a b); Int' a - Int' b = Int' (subInt a b); Int' a * Int' b = Int' (mulInt a b); negate (Int' a) = Int' (subInt 0 a); abs (Int' a) = Int' (if less a 0 then subInt 0 a else a); signum (Int' a) = Int' (if less a 0 then subInt 0 1 else if same a 0 then 0 else 1); fromInteger n = Int' (toInt n) }
instance Num Integer' where { Integer' a + Integer' b = Integer' (addInteger a b); Integer' a - Integer' b = Integer' (subInteger a b); Integer' a * Integer' b = Integer' (mulInteger a b); negate (Integer' a) = Integer' (subInteger 0 a); abs (Integer' a) = Integer' (if less a 0 then subInteger 0 a else a); signum (Integer' a) = Integer' (if less a 0 then subInteger 0 1 else if same a 0 then 0 else 1); fromInteger n = Integer' n }
instance Num Double' where { Double' a + Double' b = Double' (addD a b); Double' a - Double' b = Double' (subD a b); Double' a * Double' b = Double' (mulD a b); negate (Double' a) = Double' (mathD "neg" a); abs (Double' a) = Double' (mathD "abs" a); signum (Double' a) = Double' (mathD "sign" a); fromInteger n = Double' (intD n) }
instance Real Int' where toRational (Int' a) = fromInt a :% 1
instance Real Integer' where toRational (Integer' a) = a :% 1
instance Real Double' where toRational (Double' a) = numerD a :% denomD a
instance Enum Int' where { succ (Int' a) = Int' (addInt a 1); pred (Int' a) = Int' (subInt a 1); toEnum = Int'; fromEnum (Int' a) = a; enumFrom (Int' a) = map Int' (up a maxInt); enumFromTo (Int' a) (Int' b) = map Int' (up a b); enumFromThen (Int' a) (Int' b) = map Int' (steps a b (if less b a then minInt else maxInt)); enumFromThenTo (Int' a) (Int' b) (Int' c) = map Int' (steps a b c) }
instance Enum Integer' where { succ (Integer' a) = Integer' (addInteger a 1); pred (Integer' a) = Integer' (subInteger a 1); toEnum n = Integer' (fromInt n); fromEnum (Integer' a) = toInt a; enumFrom (Integer' a) = map Integer' (upI a); enumFromTo (Integer' a) (Integer' b) = map Integer' (upToI a b); enumFromThen (Integer' a) (Integer' b) = map Integer' (iterate (addInteger (subInteger b a)) a); enumFromThenTo (Integer' a) (Integer' b) (Integer' c) = map Integer' (stepsI a (subInteger b a) c) }
instance Enum Double' where { succ (Double' a) = Double' (addD a 1); pred (Double' a) = Double' (subD a 1); toEnum n = Double' (intD (fromInt n)); fromEnum (Double' a) = toInt (truncD a); enumFrom (Double' a) = map Double' (iterate (addD 1) a); enumFromTo (Double' a) (Double' b) = map Double' (upD a (addD b 0.5)); enumFromThen (Double' a) (Double' b) = map Double' (iterate (addD (subD b a)) a); enumFromThenTo (Double' a) (Double' b) (Double' c) = map Double' (stepsD a (subD b a) c) }
instance Enum Char' where { succ (Char' c) = Char' (chrC (addInt (ordC c) 1)); pred (Char' c) = Char' (chrC (subInt (ordC c) 1)); toEnum n = Char' (chrC n); fromEnum (Char' c) = ordC c; enumFrom (Char' a) = map (Char' . chrC) (up (ordC a) 1114111); enumFromTo (Char' a) (Char' b) = map (Char' . chrC) (up (ordC a) (ordC b)); enumFromThen (Char' a) (Char' b) = map (Char' . chrC) (steps (ordC a) (ordC b) (if less b a then 0 else 1114111)); enumFromThenTo (Char' a) (Char' b) (Char' c) = map (Char' . chrC) (steps (ordC a) (ordC b) (ordC c)) }
instance Enum Bool' where { succ (Bool' b) = if b then failJ "Prelude.Enum.Bool.succ: bad argument" else Bool' True; pred (Bool' b) = if b then Bool' False else failJ "Prelude.Enum.Bool.pred: bad argument"; toEnum n = if same n 0 then Bool' False else if same n 1 then Bool' True else failJ "Prelude.Enum.Bool.toEnum: bad argument"; fromEnum (Bool' b) = if b then 1 else 0; enumFrom (Bool' b) = if b then [Bool' True] else [Bool' False, Bool' True]; enumFromTo a b = map toEnum (up (fromEnum a) (fromEnum b)); enumFromThen a b = map toEnum (steps (fromEnum a) (fromEnum b) (if less (fromEnum b) (fromEnum a) then 0 else 1)); enumFromThenTo a b c = map toEnum (steps (fromEnum a) (fromEnum b) (fromEnum c)) }
maxInt, minInt :: Int
maxInt = 9223372036854775807
minInt = -9223372036854775808
up :: Int -> Int -> [Int]
up a b = if less b a then [] else a : (if same a b then [] else up (addInt a 1) b)
steps :: Int -> Int -> Int -> [Int]
steps a b c = map toInt (stepsI (fromInt a) (subInteger (fromInt b) (fromInt a)) (fromInt c))
upI :: Integer -> [Integer]
upI a = a : upI (addInteger a 1)
upToI, dummyI :: Integer -> Integer -> [Integer]
upToI a b = if less b a then [] else a : upToI (addInteger a 1) b
dummyI = upToI
stepsI :: Integer -> Integer -> Integer -> [Integer]
stepsI a d c = if less d 0 then down a else upw a
  where { upw x = if less c x then [] else x : upw (addInteger x d); down x = if less x c then [] else x : down (addInteger x d) }
upD :: Double -> Double -> [Double]
upD a b = go 0 where go n = let x = addD a (intD n) in if less b x then [] else x : go (addInteger n 1)
stepsD :: Double -> Double -> Double -> [Double]
stepsD a d c = go 0
  where { end = addD c (divD d 2); go n = let x = addD a (mulD (intD n) d) in if (if less d 0 then less x end else less end x) then [] else x : go (addInteger n 1) }
instance Bounded Int' where { minBound = Int' minInt; maxBound = Int' maxInt }
instance Bounded Bool' where { minBound = Bool' False; maxBound = Bool' True }
instance Bounded Char' where { minBound = Char' (chrC 0); maxBound = Char' (chrC 1114111) }
dm'enumFrom :: (Enum a) => a -> [a]
dm'enumFrom a = map toEnum (up (fromEnum a) maxInt)
dm'enumFromTo :: Enum a => a -> a -> [a]
dm'enumFromTo a b = map toEnum (up (fromEnum a) (fromEnum b))
dm'enumFromThen :: Enum a => a -> a -> [a]
dm'enumFromThen a b = map toEnum (steps (fromEnum a) (fromEnum b) maxInt)
dm'enumFromThenTo :: Enum a => a -> a -> a -> [a]
dm'enumFromThenTo a b c = map toEnum (steps (fromEnum a) (fromEnum b) (fromEnum c))
dm'succ, dm'pred :: Enum a => a -> a
dm'succ a = toEnum (addInt (fromEnum a) 1)
dm'pred a = toEnum (subInt (fromEnum a) 1)
boundedEnumFrom' :: (Enum a, Bounded a) => a -> [a]
boundedEnumFrom' a = map toEnum (up (fromEnum a) (fromEnum (maxBound `asTypeOf` a)))
instance Integral Int' where { toInteger (Int' a) = fromInt a; quot (Int' a) (Int' b) = Int' (quotInt a b); rem (Int' a) (Int' b) = Int' (remInt a b); div (Int' a) (Int' b) = Int' (divInt a b); mod (Int' a) (Int' b) = Int' (modInt a b); quotRem a b = (quot a b, rem a b); divMod a b = (div a b, mod a b) }
instance Integral Integer' where { toInteger (Integer' a) = a; quot (Integer' a) (Integer' b) = Integer' (quotInteger a b); rem (Integer' a) (Integer' b) = Integer' (remInteger a b); div (Integer' a) (Integer' b) = Integer' (divInteger a b); mod (Integer' a) (Integer' b) = Integer' (modInteger a b); quotRem a b = (quot a b, rem a b); divMod a b = (div a b, mod a b) }
instance Fractional Double' where { Double' a / Double' b = Double' (divD a b); recip (Double' a) = Double' (divD 1 a); fromRational (a :% b) = Double' (ratioD a b) }
instance RealFrac Double' where
  properFraction (Double' a) = let n = truncD a in (fromInteger n, Double' (subD a (intD n)))
  truncate (Double' a) = fromInteger (truncD a)
  floor (Double' a) = fromInteger (truncD (mathD "floor" a))
  ceiling (Double' a) = fromInteger (truncD (mathD "ceil" a))
  round (Double' a) = fromInteger (truncD (mathD "even" a))
instance Floating Double' where
  { pi = Double' (mathD "pi" 0); exp (Double' a) = Double' (mathD "exp" a); log (Double' a) = Double' (mathD "log" a); sqrt (Double' a) = Double' (mathD "sqrt" a)
  ; sin (Double' a) = Double' (mathD "sin" a); cos (Double' a) = Double' (mathD "cos" a); tan (Double' a) = Double' (mathD "tan" a)
  ; asin (Double' a) = Double' (mathD "asin" a); acos (Double' a) = Double' (mathD "acos" a); atan (Double' a) = Double' (mathD "atan" a)
  ; sinh (Double' a) = Double' (mathD "sinh" a); cosh (Double' a) = Double' (mathD "cosh" a); tanh (Double' a) = Double' (mathD "tanh" a)
  ; asinh (Double' a) = Double' (mathD "asinh" a); acosh (Double' a) = Double' (mathD "acosh" a); atanh (Double' a) = Double' (mathD "atanh" a)
  ; log1p x = log (1 + x); expm1 x = exp x - 1; log1pexp x = log1p (exp x); log1mexp x = log1p (negate (exp x)); Double' a ** Double' b = Double' (powD a b); logBase (Double' a) (Double' b) = Double' (divD (mathD "log" b) (mathD "log" a)) }
instance RealFloat Double' where { exponent _ = 0; significand x = x; scaleFloat _ x = x;  isNaN (Double' a) = isNaND a; isInfinite (Double' a) = isInfD a; isNegativeZero (Double' a) = isNegZeroD a; atan2 (Double' a) (Double' b) = Double' (atan2D a b) }
fromIntegral' :: (Integral a, Num b) => a -> b
fromIntegral' a = fromInteger (toInteger a)
realToFrac' :: (Real a, Fractional b) => a -> b
realToFrac' a = fromRational (toRational a)
subtract' :: Num a => a -> a -> a
subtract' a b = b - a
even', odd' :: Integral a => a -> Bool
even' n = n `rem` 2 == 0
odd' n = not (even' n)
gcd', lcm' :: Integral a => a -> a -> a
gcd' a b = go (abs a) (abs b) where go x y = if y == 0 then x else go y (x `rem` y)
lcm' a b = if a == 0 || b == 0 then 0 else abs ((a `quot` gcd' a b) * b)
(^) :: (Num a, Integral b) => a -> b -> a
x ^ n | n < 0 = failJ "Negative exponent"
      | n == 0 = 1
      | otherwise = go x n 1
  where go b e acc = let acc' = if odd' e then acc * b else acc in if e <= 1 then acc' else go (b * b) (e `quot` 2) acc'
(^^) :: (Fractional a, Integral b) => a -> b -> a
x ^^ n = if n >= 0 then x ^ n else recip (x ^ negate n)
dm'minus :: Num a => a -> a -> a
dm'minus a b = a + negate b
dm'negate :: Num a => a -> a
dm'negate a = fromInteger 0 - a
dm'recip :: Fractional a => a -> a
dm'recip a = 1 / a
dm'slash :: Fractional a => a -> a -> a
dm'slash a b = a * recip b
infixl 7 %
(%) :: Integral a => a -> a -> Ratio a
a % b | b == 0 = failJ "Ratio has zero denominator"
      | otherwise = let { x = a * signum b; y = abs b; g = gcd' x y } in (x `quot` g) :% (y `quot` g)
mkRationalBase10' :: Rational -> Integer -> Rational
mkRationalBase10' (a :% b) n = if n < 0 then a % (b * 10 ^ negate n) else (a * 10 ^ n) % b
numerator', denominator' :: Ratio a -> a
numerator' (a :% _) = a
denominator' (_ :% b) = b
newtype Ratio' a = Ratio' (Ratio a)
rat :: Ratio' a -> Ratio a
rat (Ratio' r) = r
instance Eq a => Eq (Ratio' a) where Ratio' (a :% b) == Ratio' (c :% d) = a == c && b == d
instance Integral a => Ord (Ratio' a) where { Ratio' (a :% b) <= Ratio' (c :% d) = a * d <= c * b; Ratio' (a :% b) < Ratio' (c :% d) = a * d < c * b }
instance Integral a => Num (Ratio' a) where { Ratio' (a :% b) + Ratio' (c :% d) = Ratio' ((a * d + c * b) % (b * d)); Ratio' (a :% b) - Ratio' (c :% d) = Ratio' ((a * d - c * b) % (b * d)); Ratio' (a :% b) * Ratio' (c :% d) = Ratio' ((a * c) % (b * d)); negate (Ratio' (a :% b)) = Ratio' (negate a :% b); abs (Ratio' (a :% b)) = Ratio' (abs a :% b); signum (Ratio' (a :% _)) = Ratio' (signum a :% 1); fromInteger n = Ratio' (fromInteger n :% 1) }
instance Integral a => Fractional (Ratio' a) where { Ratio' (a :% b) / Ratio' (c :% d) = Ratio' ((a * d) % (b * c)); recip (Ratio' (a :% b)) = Ratio' (b % a); fromRational (a :% b) = Ratio' (fromInteger a % fromInteger b) }
instance Integral a => Real (Ratio' a) where toRational (Ratio' (a :% b)) = toInteger a :% toInteger b
instance Integral a => RealFrac (Ratio' a) where properFraction (Ratio' (a :% b)) = (fromInteger (toInteger (a `quot` b)), Ratio' ((a `rem` b) :% b))
dm'truncate, dm'round, dm'ceiling, dm'floor :: (RealFrac a, Integral b) => a -> b
dm'truncate x = fst (properFraction x)
dm'floor x = let (n, r) = properFraction x in if r < 0 then n - 1 else n
dm'ceiling x = let (n, r) = properFraction x in if r > 0 then n + 1 else n
dm'round x = let { (n, r) = properFraction x; m = if r < 0 then n - 1 else n + 1; d = abs r - 0.5 } in if d < 0 then n else if d > 0 then m else if even' n then n else m

-- what GHC writes instead of a list in its own code
build' :: ((a -> [a] -> [a]) -> [a] -> [a]) -> [a]
build' f = f (:) []
augment' :: ((a -> [a] -> [a]) -> [a] -> [a]) -> [a] -> [a]
augment' f = f (:)
mapFB' :: (b -> l -> l) -> (a -> b) -> a -> l -> l
mapFB' c f x r = c (f x) r
eftIntFB', eftCharFB' :: (Int -> r -> r) -> r -> Int -> Int -> r
eftIntFB' c z a b = list_foldr' c z (up a b)
eftCharFB' = eftIntFB'
efdtIntFB' :: (Int -> r -> r) -> r -> Int -> Int -> Int -> r
efdtIntFB' c z a b d = list_foldr' c z (steps a b d)
newtype Endo' a = Endo' (a -> a)
instance Semigroup (Endo' a) where Endo' f <> Endo' g = Endo' (\x -> f (g x))
instance Monoid (Endo' a) where mempty = Endo' (\x -> x)
appEndo' :: Endo a -> a -> a
appEndo' e = case e of Endo f -> f
newtype Dual' a = Dual' a
instance Semigroup a => Semigroup (Dual' a) where Dual' a <> Dual' b = Dual' (b <> a)
instance Monoid a => Monoid (Dual' a) where mempty = Dual' mempty
newtype Sum' a = Sum' a
instance Num a => Semigroup (Sum' a) where Sum' a <> Sum' b = Sum' (a + b)
instance Num a => Monoid (Sum' a) where mempty = Sum' 0
instance Show a => Show (Sum' a) where showsPrec d (Sum' a) = showParen' (d > 10) (("Sum {getSum = " ++) . showsPrec 0 a . ('}' :))
newtype Product' a = Product' a
instance Num a => Semigroup (Product' a) where Product' a <> Product' b = Product' (a * b)
instance Num a => Monoid (Product' a) where mempty = Product' 1
newtype Any' = Any' Bool
instance Semigroup Any' where Any' a <> Any' b = Any' (a || b)
instance Monoid Any' where mempty = Any' False
newtype All' = All' Bool
instance Semigroup All' where All' a <> All' b = All' (a && b)
instance Monoid All' where mempty = All' True
newtype First' a = First' (Maybe a)
instance Semigroup (First' a) where First' a <> First' b = First' (case a of { Nothing -> b; _ -> a })
instance Monoid (First' a) where mempty = First' Nothing
newtype Last' a = Last' (Maybe a)
instance Semigroup (Last' a) where Last' a <> Last' b = Last' (case b of { Nothing -> a; _ -> b })
instance Monoid (Last' a) where mempty = Last' Nothing
newtype Max' a = Max' (Maybe a)
instance Ord a => Semigroup (Max' a) where Max' a <> Max' b = Max' (case a of { Nothing -> b; Just x -> case b of { Nothing -> a; Just y -> if x >= y then a else b } })
instance Ord a => Monoid (Max' a) where mempty = Max' Nothing
newtype Min' a = Min' (Maybe a)
instance Ord a => Semigroup (Min' a) where Min' a <> Min' b = Min' (case a of { Nothing -> b; Just x -> case b of { Nothing -> a; Just y -> if x <= y then a else b } })
instance Ord a => Monoid (Min' a) where mempty = Min' Nothing
newtype Identity' a = Identity' a
instance Functor Identity' where fmap f (Identity' a) = Identity' (f a)
instance Applicative Identity' where { pure = Identity'; Identity' f <*> Identity' a = Identity' (f a) }
instance Monad Identity' where Identity' a >>= k = k a
newtype Down' a = Down' a
instance Eq a => Eq (Down' a) where Down' a == Down' b = a == b
instance Ord a => Ord (Down' a) where { compare (Down' a) (Down' b) = compare b a; Down' a < Down' b = b < a; Down' a <= Down' b = b <= a; Down' a > Down' b = b > a; Down' a >= Down' b = b >= a }

-- characters
isSpace', isDigit', isAlpha', isAlphaNum', isLetter', isUpper', isLower', isPunctuation', isControl', isHexDigit', isAscii', isOctDigit', isSymbol', isNumber', isPrint', isSeparator', isAsciiUpper', isAsciiLower' :: Char -> Bool
isSpace' = classC "space"
isDigit' = classC "digit"
isAlpha' = classC "alpha"
isLetter' = classC "alpha"
isAlphaNum' = classC "alnum"
isUpper' = classC "upper"
isLower' = classC "lower"
isPunctuation' = classC "punct"
isSymbol' = classC "symbol"
isNumber' = classC "number"
isControl' = classC "control"
isPrint' = classC "print"
isSeparator' = classC "separator"
isHexDigit' = classC "hex"
isOctDigit' = classC "oct"
isAscii' c = ordC c < 128
isAsciiUpper' = classC "AZ"
isAsciiLower' = classC "az"
toUpper', toLower' :: Char -> Char
toUpper' = upperC
toLower' = lowerC
ord' :: Char -> Int
ord' = ordC
chr', unsafeChr' :: Int -> Char
chr' = chrC
unsafeChr' = chrC
digitToInt' :: Char -> Int
digitToInt' c | isDigit' c = ordC c - 48
              | isHexDigit' c = let n = ordC c in if n >= 97 then n - 87 else n - 55
              | otherwise = failJ ("Char.digitToInt: not a digit " ++ show c)
intToDigit' :: Int -> Char
intToDigit' n | n >= 0 && n < 10 = chrC (n + 48)
              | n >= 10 && n < 16 = chrC (n + 87)
              | otherwise = failJ ("Char.intToDigit: not a digit " ++ show n)

-- Show
dm'showsPrec :: Show a => Int -> a -> ShowS
dm'showsPrec _ x s = show x ++ s
dm'show :: Show a => a -> String
dm'show x = showsPrec 0 x ""
dm'showList :: Show a => [a] -> ShowS
dm'showList = showList__' shows'
showList__' :: (a -> ShowS) -> [a] -> ShowS
showList__' f l s = case l of { [] -> "[]" ++ s; x : r -> '[' : f x (go r) } where go = \case { [] -> ']' : s; y : r -> ',' : f y (go r) }
shows' :: Show a => a -> ShowS
shows' = showsPrec 0
showString' :: String -> ShowS
showString' = (++)
showChar' :: Char -> ShowS
showChar' = (:)
showParen' :: Bool -> ShowS -> ShowS
showParen' b p = if b then showChar' '(' . p . showChar' ')' else p
showSpace' :: ShowS
showSpace' s = ' ' : s
showCommaSpace' :: ShowS
showCommaSpace' s = ", " ++ s
appPrec', appPrec1' :: Int
appPrec' = 10
appPrec1' = 11
showNum :: Bool -> Int -> String -> ShowS
showNum neg p t s = if neg && p > 6 then '(' : t ++ (')' : s) else t ++ s
instance Show Int' where { showsPrec p (Int' n) = showNum (less n 0) p (showInt (fromInt n)); show (Int' n) = showInt (fromInt n) }
instance Show Integer' where { showsPrec p (Integer' n) = showNum (less n 0) p (showInt n); show (Integer' n) = showInt n }
instance Show Double' where { showsPrec p (Double' n) = showNum (less n 0 || isNegZeroD n) p (showD n); show (Double' n) = showD n }
instance Show Bool' where showsPrec _ (Bool' b) s = (if b then "True" else "False") ++ s
newtype Unit' = Unit' ()
instance Show Unit' where showsPrec _ _ s = "()" ++ s
instance Semigroup Unit' where a <> _ = a
instance Monoid Unit' where mempty = Unit' ()
instance Show Char' where
  showsPrec _ (Char' c) s = if same (ordC c) 39 then "'\\''" ++ s else '\'' : litChar c ('\'' : s)
  showList l s = '"' : go (map (\(Char' c) -> c) l)
    where go = \case { [] -> '"' : s; c : r | same (ordC c) 34 -> '\\' : '"' : go r
                                            | otherwise -> litChar c (guardDigits c (go r) r) }
          guardDigits c out r = case r of { d : _ | ordC c > 126 && isDigit' d -> "\\&" ++ out; 'H' : _ | same (ordC c) 14 -> "\\&" ++ out; _ -> out }
litChar :: Char -> ShowS
litChar c s
  | n > 127 = '\\' : showInt (fromInt n) ++ s
  | same n 127 = "\\DEL" ++ s
  | same n 92 = "\\\\" ++ s
  | n >= 32 = c : s
  | same n 7 = "\\a" ++ s
  | same n 8 = "\\b" ++ s
  | same n 9 = "\\t" ++ s
  | same n 10 = "\\n" ++ s
  | same n 11 = "\\v" ++ s
  | same n 12 = "\\f" ++ s
  | same n 13 = "\\r" ++ s
  | otherwise = '\\' : (names !! n) ++ s
  where { n = ordC c; names = ["NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "a", "b", "t", "n", "v", "f", "r", "SO", "SI", "DLE", "DC1", "DC2", "DC3", "DC4", "NAK", "SYN", "ETB", "CAN", "EM", "SUB", "ESC", "FS", "GS", "RS", "US"] }
showTuple :: [ShowS] -> ShowS
showTuple l s = '(' : go l where { go [] = ')' : s; go [x] = x (')' : s); go (x : r) = x (',' : go r) }
newtype Tuple2' a b = Tuple2' (a, b)
instance (Show a, Show b) => Show (Tuple2' a b) where showsPrec _ (Tuple2' (a, b)) = showTuple [shows' a, shows' b]
newtype Tuple3' a b c = Tuple3' (a, b, c)
instance (Show a, Show b, Show c) => Show (Tuple3' a b c) where showsPrec _ (Tuple3' (a, b, c)) = showTuple [shows' a, shows' b, shows' c]
newtype Tuple4' a b c d = Tuple4' (a, b, c, d)
instance (Show a, Show b, Show c, Show d) => Show (Tuple4' a b c d) where showsPrec _ (Tuple4' (a, b, c, d)) = showTuple [shows' a, shows' b, shows' c, shows' d]
instance (Semigroup a, Semigroup b) => Semigroup (Tuple2' a b) where Tuple2' (a, b) <> Tuple2' (c, d) = Tuple2' (a <> c, b <> d)
instance (Monoid a, Monoid b) => Monoid (Tuple2' a b) where mempty = Tuple2' (mempty, mempty)
instance Show a => Show (Ratio' a) where showsPrec p (Ratio' (a :% b)) = showParen' (p > 7) (showsPrec 8 a . (" % " ++) . showsPrec 8 b)
instance Show Text' where showsPrec p (Text' t) = showsPrec p (unpackJ t)
newtype NonEmpty' a = NonEmpty' (NonEmpty a)
instance Show a => Show (NonEmpty' a) where showsPrec p (NonEmpty' (a :| l)) = showParen' (p > 5) (showsPrec 6 a . (" :| " ++) . showsPrec 6 l)

-- Semigroup, Monoid, IsString
instance Semigroup Text' where Text' a <> Text' b = Text' (appendT a b)
instance Monoid Text' where { mempty = Text' (packJ ""); mconcat l = Text' (concatT (map (\(Text' t) -> t) l)) }
instance IsString Text' where fromString s = Text' (packJ s)
instance (a ~ Char) => IsString (List' a) where fromString s = List' s
newtype Maybe' a = Maybe' (Maybe a)
instance Semigroup a => Semigroup (Maybe' a) where Maybe' a <> Maybe' b = Maybe' (case a of { Nothing -> b; Just x -> case b of { Nothing -> a; Just y -> Just (x <> y) } })
instance Semigroup a => Monoid (Maybe' a) where mempty = Maybe' Nothing
instance Applicative Maybe' where { pure a = Maybe' (Just a); Maybe' f <*> Maybe' a = Maybe' (applicativeMaybe f a) }
instance Functor Maybe' where fmap f (Maybe' m) = Maybe' (case m of { Nothing -> Nothing; Just a -> Just (f a) })
instance Monad Maybe' where Maybe' m >>= k = case m of { Nothing -> Maybe' Nothing; Just a -> k a }
instance MonadFail Maybe' where fail _ = Maybe' Nothing
instance Alternative Maybe' where { empty = Maybe' Nothing; Maybe' a <|> Maybe' b = Maybe' (case a of { Nothing -> b; _ -> a }) }
instance MonadPlus Maybe'
newtype Either' e a = Either' (Either e a)
instance Functor (Either' e) where fmap f (Either' m) = Either' (case m of { Left e -> Left e; Right a -> Right (f a) })
instance Applicative (Either' e) where { pure a = Either' (Right a); Either' f <*> Either' a = Either' (case f of { Left e -> Left e; Right g -> case a of { Left e -> Left e; Right x -> Right (g x) } }) }
instance Monad (Either' e) where Either' m >>= k = case m of { Left e -> Either' (Left e); Right a -> k a }
newtype Ordering' = Ordering' Ordering
instance Semigroup Ordering' where Ordering' a <> Ordering' b = Ordering' (case a of { EQ -> b; _ -> a })
instance Monoid Ordering' where mempty = Ordering' EQ
