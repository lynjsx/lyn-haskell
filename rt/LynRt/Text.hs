{-# LANGUAGE OverloadedStrings, LambdaCase #-}
-- | Data.Text for the browser, where a Text is a string of JavaScript. Characters count as in Haskell, not as UTF-16.
module LynRt.Text where
import GHC.Stack (HasCallStack)
import Data.Char
import Data.List qualified as L
import Data.Text (Text)
import LynRt.Js

pack' :: String -> Text
pack' = packJ
unpack' :: Text -> String
unpack' = unpackJ
via :: (String -> String) -> Text -> Text
via f t = packJ (f (unpackJ t))
two :: (String, String) -> (Text, Text)
two (a, b) = (packJ a, packJ b)
empty' :: Text
empty' = ""
singleton' :: Char -> Text
singleton' c = packJ [c]
cons' :: Char -> Text -> Text
cons' c t = appendT (packJ [c]) t
snoc' :: Text -> Char -> Text
snoc' t c = appendT t (packJ [c])
append' :: Text -> Text -> Text
append' = appendT
uncons' :: Text -> Maybe (Char, Text)
uncons' t = case unpackJ t of { [] -> Nothing; c : r -> Just (c, packJ r) }
unsnoc' :: Text -> Maybe (Text, Char)
unsnoc' t = case unpackJ t of { [] -> Nothing; l -> Just (packJ (init l), last l) }
head', last' :: HasCallStack => Text -> Char
head' t = head (unpackJ t)
last' t = last (unpackJ t)
tail', init' :: HasCallStack => Text -> Text
tail' = via tail
init' = via init
null' :: Text -> Bool
null' t = sameText t ""
length' :: Text -> Int
length' = lengthT
compareLength' :: Text -> Int -> Ordering
compareLength' t n = compare (lengthT t) n
map' :: (Char -> Char) -> Text -> Text
map' f = via (map f)
intercalate' :: Text -> [Text] -> Text
intercalate' = joinT
intersperse' :: Char -> Text -> Text
intersperse' c = via (L.intersperse c)
reverse' :: Text -> Text
reverse' = via reverse
replace' :: HasCallStack => Text -> Text -> Text -> Text
replace' = replaceT
toUpper', toLower', toCaseFold', toTitle' :: Text -> Text
toUpper' = upperT
toLower' = lowerT
toCaseFold' = lowerT
toTitle' = via (go True) where go start = \case { [] -> []; c : r | isAlpha c -> (if start then Data.Char.toUpper c else Data.Char.toLower c) : go False r
                                                             | otherwise -> c : go (c /= '\'') r }
justifyLeft', justifyRight', center' :: Int -> Char -> Text -> Text
justifyLeft' k c t = let n = lengthT t in if n >= k then t else appendT t (replicateC (k - n) c)
justifyRight' k c t = let n = lengthT t in if n >= k then t else appendT (replicateC (k - n) c) t
center' k c t = let { n = lengthT t; d = k - n; r = d `div` 2; l = d - r } in if n >= k then t else appendT (replicateC l c) (appendT t (replicateC r c))
replicateC :: Int -> Char -> Text
replicateC n c = packJ (replicate n c)
foldl' , foldl'' :: (a -> Char -> a) -> a -> Text -> a
foldl' f z t = foldl f z (unpackJ t)
foldl'' f z t = L.foldl' f z (unpackJ t)
foldr' :: (Char -> a -> a) -> a -> Text -> a
foldr' f z t = foldr f z (unpackJ t)
concat' :: [Text] -> Text
concat' = concatT
concatMap' :: (Char -> Text) -> Text -> Text
concatMap' f t = concatT (map f (unpackJ t))
any', all' :: (Char -> Bool) -> Text -> Bool
any' p t = any p (unpackJ t)
all' p t = all p (unpackJ t)
maximum', minimum' :: HasCallStack => Text -> Char
maximum' t = maximum (unpackJ t)
minimum' t = minimum (unpackJ t)
take', drop', takeEnd', dropEnd' :: Int -> Text -> Text
take' n = via (take n)
drop' n = via (drop n)
takeEnd' n t = via (drop (max 0 (lengthT t - max 0 n))) t
dropEnd' n t = via (take (lengthT t - max 0 n)) t
takeWhile', takeWhileEnd', dropWhile', dropWhileEnd', dropAround', filter' :: (Char -> Bool) -> Text -> Text
takeWhile' p = via (takeWhile p)
takeWhileEnd' p = via (reverse . takeWhile p . reverse)
dropWhile' p = via (dropWhile p)
dropWhileEnd' p = via (reverse . dropWhile p . reverse)
dropAround' p = via (reverse . dropWhile p . reverse . dropWhile p)
filter' p = via (filter p)
strip', stripStart', stripEnd' :: Text -> Text
strip' = dropAround' isSpace
stripStart' = dropWhile' isSpace
stripEnd' = dropWhileEnd' isSpace
splitAt' :: Int -> Text -> (Text, Text)
splitAt' n t = two (splitAt n (unpackJ t))
span', break', partition' :: (Char -> Bool) -> Text -> (Text, Text)
span' p t = two (span p (unpackJ t))
break' p t = two (break p (unpackJ t))
partition' p t = two (L.partition p (unpackJ t))
breakOn', breakOnEnd' :: HasCallStack => Text -> Text -> (Text, Text)
breakOn' n t = case splitT n t of { [a] -> (a, ""); a : r -> (a, appendT n (joinT n r)); [] -> (t, "") }
breakOnEnd' n t = case reverse (splitT n t) of { [a] -> ("", a); a : r -> (appendT (joinT n (reverse r)) n, a); [] -> ("", t) }
splitOn' :: HasCallStack => Text -> Text -> [Text]
splitOn' = splitT
split' :: (Char -> Bool) -> Text -> [Text]
split' p t = go (unpackJ t) where go s = let (a, r) = break p s in packJ a : (case r of { [] -> []; _ : q -> go q })
chunksOf' :: Int -> Text -> [Text]
chunksOf' k t = if k <= 0 then [] else go (unpackJ t) where go s = if null s then [] else let (a, r) = splitAt k s in packJ a : go r
lines', words' :: Text -> [Text]
lines' t = map packJ (lines (unpackJ t))
words' t = map packJ (words (unpackJ t))
unlines', unwords' :: [Text] -> Text
unlines' l = concatT (map (`snoc'` '\n') l)
unwords' = joinT " "
isPrefixOf', isSuffixOf', isInfixOf' :: Text -> Text -> Bool
isPrefixOf' = startsT
isSuffixOf' = endsT
isInfixOf' = hasT
stripPrefix', stripSuffix' :: Text -> Text -> Maybe Text
stripPrefix' a t = if startsT a t then Just (drop' (lengthT a) t) else Nothing
stripSuffix' a t = if endsT a t then Just (dropEnd' (lengthT a) t) else Nothing
elem' :: Char -> Text -> Bool
elem' c t = elem c (unpackJ t)
find' :: (Char -> Bool) -> Text -> Maybe Char
find' p t = L.find p (unpackJ t)
index' :: HasCallStack => Text -> Int -> Char
index' t n = unpackJ t !! n
findIndex' :: (Char -> Bool) -> Text -> Maybe Int
findIndex' p t = L.findIndex p (unpackJ t)
count' :: HasCallStack => Text -> Text -> Int
count' n t = length (splitT n t) - 1
zipWith' :: (Char -> Char -> Char) -> Text -> Text -> Text
zipWith' f a b = packJ (zipWith f (unpackJ a) (unpackJ b))
zip' :: Text -> Text -> [(Char, Char)]
zip' a b = zip (unpackJ a) (unpackJ b)
replicate' :: Int -> Text -> Text
replicate' n t = concatT (replicate n t)
show' :: Show a => a -> Text
show' x = packJ (show x)
tails', inits' :: Text -> [Text]
tails' t = map packJ (L.tails (unpackJ t))
inits' t = map packJ (L.inits (unpackJ t))
group' :: Text -> [Text]
group' t = map packJ (L.group (unpackJ t))
transpose' :: [Text] -> [Text]
transpose' l = map packJ (L.transpose (map unpackJ l))
-- Data.Text.Read
decimal' :: Integral a => Text -> Either String (a, Text)
decimal' t = case span isDigit (unpackJ t) of { ([], _) -> Left "input does not start with a digit"; (ds, r) -> Right (fromInteger (L.foldl' (\n c -> n * 10 + toInteger (digitToInt c)) 0 ds), packJ r) }
signed' :: Num a => (Text -> Either String (a, Text)) -> Text -> Either String (a, Text)
signed' f t = case unpackJ t of { '-' : r -> fmap (\(n, q) -> (negate n, q)) (f (packJ r)); '+' : r -> f (packJ r); _ -> f t }
double' :: Text -> Either String (Double, Text)
double' t = case unpackJ t of
    '-' : r -> fmap (\(n, q) -> (negate n, q)) (number r)
    '+' : r -> number r
    r -> number r
  where number s = case span isDigit s of
          ([], _) -> Left "input does not start with a digit"
          (a, r) -> let { (b, r1) = case r of { '.' : q | (d@(_ : _), z) <- span isDigit q -> (d, z); _ -> ([], r) }
                        ; (e, r2) = case r1 of { x : q | x == 'e' || x == 'E' -> (case q of { '-' : z | (d@(_ : _), y) <- span isDigit z -> (negate (int d), y); '+' : z | (d@(_ : _), y) <- span isDigit z -> (int d, y); z | (d@(_ : _), y) <- span isDigit z -> (int d, y); _ -> (0, r1) }); _ -> (0, r1) } }
                    in Right (fromRational (toRational (int (a ++ b)) * 10 ^^ (e - toInteger (length b))), packJ r2)
        int :: String -> Integer
        int = L.foldl' (\n c -> n * 10 + toInteger (digitToInt c)) 0
