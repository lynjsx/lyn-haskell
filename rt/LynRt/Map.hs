{-# LANGUAGE LambdaCase #-}
-- | Data.Map for the browser: a list in the order of its keys. Right for the sizes that a page shows.
module LynRt.Map where
import Data.Foldable qualified as F
import Data.List qualified as L
import Data.Maybe (fromMaybe, isJust)

newtype Map' k a = Map' [(k, a)]
l_ :: Map' k a -> [(k, a)]
l_ (Map' l) = l
instance (Eq k, Eq a) => Eq (Map' k a) where Map' a == Map' b = a == b
instance (Ord k, Ord a) => Ord (Map' k a) where compare (Map' a) (Map' b) = compare a b
instance (Show k, Show a) => Show (Map' k a) where showsPrec d (Map' l) = showParen (d > 10) (showString "fromList " . shows l)
instance Functor (Map' k) where fmap f (Map' l) = Map' [ (k, f a) | (k, a) <- l ]
instance Foldable (Map' k) where { foldr f z (Map' l) = F.foldr (\(_, a) r -> f a r) z l; toList (Map' l) = L.map snd l; length (Map' l) = length l; null (Map' l) = null l }
instance Traversable (Map' k) where traverse f (Map' l) = fmap Map' (traverse (\(k, a) -> fmap (\b -> (k, b)) (f a)) l)
instance Ord k => Semigroup (Map' k a) where (<>) = union'
instance Ord k => Monoid (Map' k a) where mempty = Map' []

empty' :: Map' k a
empty' = Map' []
singleton' :: k -> a -> Map' k a
singleton' k a = Map' [(k, a)]
fromList' :: Ord k => [(k, a)] -> Map' k a
fromList' = fromListWith' const
fromListWith' :: Ord k => (a -> a -> a) -> [(k, a)] -> Map' k a
fromListWith' f = fromListWithKey' (\_ a b -> f a b)
fromListWithKey' :: Ord k => (k -> a -> a -> a) -> [(k, a)] -> Map' k a
fromListWithKey' f l = Map' (go (L.sortBy (\a b -> compare (fst a) (fst b)) l))
  where go = \case { (k, a) : (j, b) : r | k == j -> go ((k, f k b a) : r); x : r -> x : go r; [] -> [] }
fromAscList' :: Eq k => [(k, a)] -> Map' k a
fromAscList' l = Map' (go l) where go = \case { (a, _) : r@((b, _) : _) | a == b -> go r; x : r -> x : go r; [] -> [] }
fromDistinctAscList' :: [(k, a)] -> Map' k a
fromDistinctAscList' = Map'
insert' :: Ord k => k -> a -> Map' k a -> Map' k a
insert' = insertWith' const
insertWith' :: Ord k => (a -> a -> a) -> k -> a -> Map' k a -> Map' k a
insertWith' f = insertWithKey' (\_ a b -> f a b)
insertWithKey' :: Ord k => (k -> a -> a -> a) -> k -> a -> Map' k a -> Map' k a
insertWithKey' f k a = alter' (\case { Nothing -> Just a; Just b -> Just (f k a b) }) k
delete' :: Ord k => k -> Map' k a -> Map' k a
delete' k (Map' l) = Map' (filter (\(j, _) -> j /= k) l)
alter' :: Ord k => (Maybe a -> Maybe a) -> k -> Map' k a -> Map' k a
alter' f k (Map' l) = Map' (go l)
  where new r m = case m of { Nothing -> r; Just b -> (k, b) : r }
        go m = case m of { [] -> new [] (f Nothing); x@(j, a) : r -> case compare k j of { LT -> new m (f Nothing); EQ -> new r (f (Just a)); GT -> x : go r } }
adjust' :: Ord k => (a -> a) -> k -> Map' k a -> Map' k a
adjust' f k (Map' l) = Map' [ (j, if j == k then f a else a) | (j, a) <- l ]
adjustWithKey' :: Ord k => (k -> a -> a) -> k -> Map' k a -> Map' k a
adjustWithKey' f k = adjust' (f k) k
update' :: Ord k => (a -> Maybe a) -> k -> Map' k a -> Map' k a
update' f = alter' (>>= f)
lookup' :: Ord k => k -> Map' k a -> Maybe a
lookup' k (Map' l) = L.lookup k l
infixl 9 !, !?
(!) :: Ord k => Map' k a -> k -> a
m ! k = fromMaybe (error "Map.!: given key is not an element in the map") (lookup' k m)
(!?) :: Ord k => Map' k a -> k -> Maybe a
m !? k = lookup' k m
findWithDefault' :: Ord k => a -> k -> Map' k a -> a
findWithDefault' d k m = fromMaybe d (lookup' k m)
member', notMember' :: Ord k => k -> Map' k a -> Bool
member' k m = isJust (lookup' k m)
notMember' k m = not (member' k m)
null' :: Map' k a -> Bool
null' (Map' l) = null l
size' :: Map' k a -> Int
size' (Map' l) = length l
toList', assocs', toAscList', toDescList' :: Map' k a -> [(k, a)]
toList' = l_
assocs' = l_
toAscList' = l_
toDescList' = reverse . l_
keysSet' :: Map' k a -> [k]
keysSet' = map fst . l_
keys' :: Map' k a -> [k]
keys' = map fst . l_
elems' :: Map' k a -> [a]
elems' = map snd . l_
map' :: (a -> b) -> Map' k a -> Map' k b
map' f = fmap f
mapWithKey' :: (k -> a -> b) -> Map' k a -> Map' k b
mapWithKey' f (Map' l) = Map' [ (k, f k a) | (k, a) <- l ]
filter' :: (a -> Bool) -> Map' k a -> Map' k a
filter' p (Map' l) = Map' (L.filter (p . snd) l)
filterWithKey' :: (k -> a -> Bool) -> Map' k a -> Map' k a
filterWithKey' p (Map' l) = Map' (L.filter (uncurry p) l)
partition' :: (a -> Bool) -> Map' k a -> (Map' k a, Map' k a)
partition' p m = (filter' p m, filter' (not . p) m)
mapMaybe' :: (a -> Maybe b) -> Map' k a -> Map' k b
mapMaybe' f (Map' l) = Map' [ (k, b) | (k, a) <- l, Just b <- [f a] ]
mapKeys' :: Ord j => (k -> j) -> Map' k a -> Map' j a
mapKeys' f (Map' l) = fromList' [ (f k, a) | (k, a) <- l ]
foldr' :: (a -> b -> b) -> b -> Map' k a -> b
foldr' f z m = F.foldr f z (elems' m)
foldl' :: (b -> a -> b) -> b -> Map' k a -> b
foldl' f z m = F.foldl f z (elems' m)
foldrWithKey' :: (k -> a -> b -> b) -> b -> Map' k a -> b
foldrWithKey' f z (Map' l) = F.foldr (\(k, a) -> f k a) z l
foldlWithKey' :: (b -> k -> a -> b) -> b -> Map' k a -> b
foldlWithKey' f z (Map' l) = F.foldl (\b (k, a) -> f b k a) z l
union' :: Ord k => Map' k a -> Map' k a -> Map' k a
union' = unionWith' const
unionWith' :: Ord k => (a -> a -> a) -> Map' k a -> Map' k a -> Map' k a
unionWith' f (Map' a) (Map' b) = Map' (go a b)
  where go = \cases { [] y -> y; x [] -> x; m@(x@(i, u) : r) n@(y@(j, v) : s) -> case compare i j of { LT -> x : go r n; GT -> y : go m s; EQ -> (i, f u v) : go r s } }
unions' :: (Foldable f, Ord k) => f (Map' k a) -> Map' k a
unions' = F.foldl union' empty'
unionsWith' :: (Foldable f, Ord k) => (a -> a -> a) -> f (Map' k a) -> Map' k a
unionsWith' f = F.foldl (unionWith' f) empty'
difference' :: Ord k => Map' k a -> Map' k b -> Map' k a
difference' (Map' a) m = Map' [ x | x@(k, _) <- a, notMember' k m ]
infixl 9 \\
(\\) :: Ord k => Map' k a -> Map' k b -> Map' k a
(\\) = difference'
intersection' :: Ord k => Map' k a -> Map' k b -> Map' k a
intersection' = intersectionWith' const
intersectionWith' :: Ord k => (a -> b -> c) -> Map' k a -> Map' k b -> Map' k c
intersectionWith' f (Map' a) m = Map' [ (k, f x y) | (k, x) <- a, Just y <- [lookup' k m] ]
lookupMin', lookupMax' :: Map' k a -> Maybe (k, a)
lookupMin' (Map' l) = case l of { [] -> Nothing; x : _ -> Just x }
lookupMax' (Map' l) = case l of { [] -> Nothing; _ -> Just (last l) }
