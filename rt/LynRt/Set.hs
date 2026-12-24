{-# LANGUAGE LambdaCase #-}
-- | Data.Set for the browser: a list in order, without repetitions.
module LynRt.Set where
import Data.Foldable qualified as F
import Data.List qualified as L

newtype Set' a = Set' [a]
instance Eq a => Eq (Set' a) where Set' a == Set' b = a == b
instance Ord a => Ord (Set' a) where compare (Set' a) (Set' b) = compare a b
instance Show a => Show (Set' a) where showsPrec d (Set' l) = showParen (d > 10) (showString "fromList " . shows l)
instance Foldable Set' where { foldr f z (Set' l) = F.foldr f z l; toList (Set' l) = l; length (Set' l) = length l; null (Set' l) = null l }
instance Ord a => Semigroup (Set' a) where (<>) = union'
instance Ord a => Monoid (Set' a) where mempty = Set' []

empty' :: Set' a
empty' = Set' []
singleton' :: a -> Set' a
singleton' a = Set' [a]
fromList' :: Ord a => [a] -> Set' a
fromAscList' :: Eq a => [a] -> Set' a
fromDistinctAscList' :: [a] -> Set' a
fromList' l = Set' (go (L.sort l)) where go = \case { a : b : r | a == b -> go (b : r); a : r -> a : go r; [] -> [] }
fromAscList' l = Set' (go l) where go = \case { a : r@(b : _) | a == b -> go r; x : r -> x : go r; [] -> [] }
fromDistinctAscList' = Set'
toList', toAscList', elems', toDescList' :: Set' a -> [a]
toList' (Set' l) = l
toAscList' (Set' l) = l
elems' (Set' l) = l
toDescList' (Set' l) = reverse l
insert', delete' :: Ord a => a -> Set' a -> Set' a
insert' a s@(Set' l) = if member' a s then s else Set' (L.insert a l)
delete' a (Set' l) = Set' (L.filter (/= a) l)
member', notMember' :: Ord a => a -> Set' a -> Bool
member' a (Set' l) = L.elem a l
notMember' a s = not (member' a s)
null' :: Set' a -> Bool
null' (Set' l) = null l
size' :: Set' a -> Int
size' (Set' l) = length l
union', difference', intersection' :: Ord a => Set' a -> Set' a -> Set' a
union' (Set' a) (Set' b) = fromList' (a ++ b)
difference' (Set' a) s = Set' [ x | x <- a, notMember' x s ]
intersection' (Set' a) s = Set' [ x | x <- a, member' x s ]
infixl 9 \\
(\\) :: Ord a => Set' a -> Set' a -> Set' a
(\\) = difference'
unions' :: (Foldable f, Ord a) => f (Set' a) -> Set' a
unions' = F.foldl union' empty'
isSubsetOf' :: Ord a => Set' a -> Set' a -> Bool
isSubsetOf' (Set' a) s = all (`member'` s) a
map' :: Ord b => (a -> b) -> Set' a -> Set' b
map' f (Set' l) = fromList' (L.map f l)
filter' :: (a -> Bool) -> Set' a -> Set' a
filter' p (Set' l) = Set' (L.filter p l)
partition' :: (a -> Bool) -> Set' a -> (Set' a, Set' a)
partition' p s = (filter' p s, filter' (not . p) s)
foldr' :: (a -> b -> b) -> b -> Set' a -> b
foldr' f z (Set' l) = F.foldr f z l
lookupMin', lookupMax' :: Set' a -> Maybe a
lookupMin' (Set' l) = case l of { [] -> Nothing; x : _ -> Just x }
lookupMax' (Set' l) = case l of { [] -> Nothing; _ -> Just (last l) }
