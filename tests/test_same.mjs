// What the server draws and what the browser draws must be the same HTML. The browser only touches what changed, so
// comparing after a click says nothing about the rest. Here the whole part goes away and comes back: after two clicks
// every expression in it was worked out by the browser.
import { JSDOM } from 'jsdom';
import { app, ask, serve, open, check, same, done } from './lib.mjs';

// The names are state: see STATE. What isn't Text, a number or a list of them is shown with tshow
const show = l => l.map(e => `tshow (${e})`);
const EXPRESSIONS = [
  'text', 'empty', 'n', 'dec', 'neg', 'big', 'tiny', 'huge', 'list', 'many', 'chars', 'nothing', 'something', "'x'", '()',
  ...show(['text', 'empty', 'utf', 'n', 'dec', 'neg', 'big', 'tiny', 'huge', 'list', 'many', 'chars', 'nothing', 'something', 'n > 3', "'\\''", "'\\n'", '()', '(n, text)', '(1 :: Int, True, dec)', 'who', 'shape', 'shapes', 'colour', 'Left n :: Either Int Text', 'Just (-n)', 'Just neg', '[Just (-1), Nothing]', 'order', 'numbers', 'Pair 1 2', 'n :*: (n :*: 1)', 'Neg (-n)']),
  // whole numbers: 64 bits, and as many as it takes
  'n + 1', 'n * n', 'n - 100', '-n', 'abs (-n)', 'signum (-n)', 'negate n', ...show(['n `div` 2', 'n `mod` 3', '(-n) `div` 2', '(-n) `mod` 3', '(-n) `quot` 2', '(-n) `rem` 3', 'n `div` (-2)', 'n `mod` (-3)', 'n `divMod` (-3)', '(-n) `quotRem` 3', 'gcd n 21', 'lcm n 6', 'n ^ (3 :: Int)', 'n ^ (30 :: Int)', 'big * big', 'big * 1000', 'big * big `div` 7', 'big * big `mod` 1000',
    'maxBound :: Int', 'minBound :: Int', '(maxBound :: Int) + n', '(minBound :: Int) - 1', 'negate (minBound :: Int)', 'abs (minBound :: Int)', 'big * 3037000500', '9007199254740993 + n', '(9007199254740993 :: Int) * 3', 'even n', 'odd n', 'fromIntegral n * dec', 'fromIntegral big * dec', 'huge2', 'huge2 * huge2', 'huge2 `div` 7', 'negate huge2 `mod` 1000007', 'huge2 `quot` (-3)', 'negate huge2 `rem` 10', 'toInteger big * toInteger big', 'fromInteger (huge2 * huge2) :: Int', 'fromIntegral huge2 + (1 :: Int)', 'compare huge2 (huge2 + 1)', 'huge2 == huge2 + 0', '2 ^ (100 :: Int) :: Integer', 'product [1 .. 25 :: Integer]', 'product [1 .. 25 :: Int]', 'fromIntegral (n * 1000) :: Integer', 'succ n', 'pred n', 'fromEnum \'a\'', 'toEnum 98 :: Char', 'min n 3', 'max n 3', 'subtract 1 n', 'until (> 1000) (* 2) n']),
  // Double
  'dec + 0.1 + 0.2', 'dec * 1.5', 'dec / 3', '0.1 + 0.2 :: Double', '1 / 3 :: Double', 'fromIntegral n / 2 :: Double', '12.0 :: Double', '1.0e21 :: Double', '1.5e300 * 1.0e10 :: Double', 'dec / 1000000',
  ...show(['dec * 2', 'neg / 7', 'dec / 0', 'neg / 0', 'isNaN (0 / (dec - dec))', 'truncate neg :: Int', 'round neg :: Int', 'round dec :: Int', 'round (3.5 :: Double) :: Int', 'floor neg :: Int', 'ceiling neg :: Int', 'floor (1.0e18 :: Double) :: Int', 'truncate (1.0e20 :: Double) :: Integer', 'sqrt 2 :: Double', 'pi :: Double', 'exp 1 :: Double', 'sin dec', 'atan2 dec 3', 'dec ** 3', 'dec ^ (3 :: Int)', 'dec ^^ (-2 :: Int)', 'logBase 2 8 :: Double', '1.0e7 :: Double', '0.1 :: Double', '1.0e-2 :: Double', '123456.789 :: Double', '12345678.9 :: Double', '5.0e-324 :: Double', 'fromIntegral (maxBound :: Int) :: Double', 'realToFrac dec :: Double', 'negate 0 :: Double', 'properFraction neg :: (Int, Double)', 'min dec neg', 'dec == 2.5', 'compare dec neg', 'signum neg']),
  // text
  'text <> "!"', 'T.toUpper text', 'T.toUpper utf', 'T.toLower utf', 'T.strip blank', 'T.take 3 utf', 'T.drop 3 utf', 'T.takeEnd 1 utf', 'T.dropEnd 1 utf', 'T.reverse utf', 'T.intercalate ", " many', 'T.concat many', 'T.unwords many', 'T.replace "cup" "mug" text', 'T.pack chars', 'T.pack (show n)', 'T.unpack text', 'T.justifyLeft 10 \'.\' "ab"', 'T.justifyRight 10 \'.\' "ab"', 'T.center 9 \'.\' "ab"', 'T.filter (/= \'a\') utf', 'T.map toUpper utf', 'T.takeWhile (/= \' \') text', 'T.dropWhile (/= \' \') text', 'T.dropAround (== \'T\') text', 'T.replicate 3 "ab"', 'T.singleton \'q\'', 'T.concatMap (T.replicate 2 . T.singleton) "abc"', 'T.toTitle "ab cd"', 'T.cons \'a\' "b"', 'T.snoc "b" \'a\'', 'T.unlines many', '(T.zip "ab" "cde" == [(\'a\', \'c\'), (\'b\', \'d\')]) `orElse` "zip"',
  ...show(['T.length utf', 'T.length text', 'T.null empty', 'T.splitOn "," "a,b,,c"', 'T.words blank', 'T.lines "a\\nb\\n\\nc"', '"cup" `T.isInfixOf` text', '"Tea" `T.isPrefixOf` text', '"</b>" `T.isSuffixOf` text', 'T.breakOn "&" text', 'T.span isAlpha text', 'T.splitAt 3 text', 'T.uncons empty', 'T.uncons text', 'T.unsnoc text', 'T.index text 2', 'T.count "a" "banana"', 'T.chunksOf 2 "abcde"', 'T.stripPrefix "Tea" text', 'T.stripSuffix "x" text', 'T.any isDigit text', 'T.all isAlpha "abc"', 'T.foldl\' (\\a c -> a + ord c) 0 "abc"', 'compare text utf', 'text < utf', 'text == text', 'T.find (== \'c\') text', 'T.partition isUpper "aBcD"', 'T.split (== \',\') "a,b"', 'T.zipWith max "abc" "bab"', 'T.empty', 'readText "12" :: Maybe Int', 'readText "x" :: Maybe Int', 'readText " 7 " :: Maybe Int', 'readText "2.5" :: Maybe Double', 'readText "-3" :: Maybe Int']),
  // String and Char
  'chars ++ "!"', 'reverse chars', 'map toUpper chars', 'concat ["a", chars]', '(words "a  b c" == ["a", "b", "c"]) `orElse` "words"', 'unwords ["a", "b"] ++ ""', 'show n ++ "/" ++ show dec', 'replicate n \'x\'', 'take 2 chars', 'filter isAlpha "a1b2"', 'zipWith const chars [1 :: Int ..]',
  ...show(['lines "a\\nb"', 'unlines ["a", "b"]', 'words "a  b c"', 'length chars', 'ord \'é\'', 'chr 233', 'isUpper \'A\'', 'isSpace \' \'', 'digitToInt \'f\'', 'intToDigit 11', 'isAlphaNum \'_\'', 'isPunctuation \'!\'', 'chars < "abd"', 'read "42" :: Int', '"tab\\tquote\\"\\1234x\\SOH"', "'é'", '"\\1234\\&5"']),
  // lists
  'sum list', 'product list', 'maximum list', 'minimum list', 'length list', 'map (* 2) list', 'filter (> 1) list', 'reverse list', 'sort list', '[x * 2 | x <- list, x > 1]', '[1 .. n]', '[1, 3 .. n]', '[n, n - 1 .. 1]', 'foldr (+) 0 list', "foldl' (-) 100 list", 'head (reverse list)', 'list !! 1', 'sum (takeWhile (< 100) (iterate (* 2) 1))', 'take 5 (cycle list)', 'concatMap (\\x -> [x, x]) list',
  ...show(['[ (x, y) | x <- list, y <- "ab" ]', 'zip list many', 'zip3 list many chars', 'unzip (zip list many)', 'span (> 2) list', 'break (< 2) list', 'splitAt 1 list', 'dropWhile (> 2) list', 'elem 3 list', '3 `notElem` list', 'lookup 2 (zip list many)', 'any even list', 'all even list', 'and [True, n > 3]', 'or [False, n > 100]', 'null list', 'last list', 'init list', 'tail list', 'scanl (+) 0 list', 'scanl1 (+) list', 'scanr (+) 0 list', 'replicate 2 True', 'sortOn negate list', 'sortBy (comparing Down) list', 'sortBy (comparing snd <> comparing fst) (zip list many)', 'groupBy ((==) `on` (`div` 2)) list', 'group (sort (list ++ list))', 'nub (list ++ list)', 'partition even list', 'insert 2 [1, 3 :: Int]', 'delete 1 list', 'list \\\\ [1]', 'union list [9, 1]', 'intersect list [1, 2]', 'intercalate ", " ["a", "b"]', 'intersperse 0 list', 'transpose ["abc", "de"]', 'subsequences list', 'permutations list', 'isPrefixOf [3] list', 'isSuffixOf [2] list', 'isInfixOf [1] list', 'stripPrefix [3] list', 'find even list', 'findIndex even list', 'elemIndex 2 list', 'elemIndices 2 list', 'zipWith3 (\\a b c -> a + b + c) list list list', 'tails list', 'inits list', 'unfoldr (\\x -> if x > 3 then Nothing else Just (x, x + 1)) n', 'mapAccumL (\\a x -> (a + x, a * x)) 0 list', 'genericLength list :: Integer', 'foldl\' (flip (:)) [] list', 'maximumBy (comparing negate) list', 'minimumBy (comparing negate) list', 'sum []  :: Int', '[LT ..]', 'uncons list', 'concat [[1], list]', 'mconcat ["a", "b" :: Text]', 'sequence [Just 1, Just n]', 'traverse (\\x -> if x > 0 then Just x else Nothing) list', 'mapM (\\x -> [x, x + 1]) [1, 2 :: Int]', 'zip [1 :: Int ..] many', 'singleton n', 'dropWhileEnd (< 3) list', 'iterate (`div` 2) n !! 2', 'lookup "x" [("x", 1 :: Int)]', 'compare list [3, 2]', 'list < [4]', 'foldMap (\\x -> [x, x]) list']),
  // Maybe, Either, tuples, functions
  'fromMaybe 0 something', 'maybe "none" tshow nothing', 'either tshow id (Right text :: Either Int Text)', 'fst (n, text)', 'snd (n, text)', 'uncurry (+) (n, 1)', 'curry fst n text', 'flip (-) 1 n', '((+ 1) . (* 2)) n', '($ n) (+ 1)', '(`div` 2) n', '(subtract 3) n', 'id n', 'const n text', 'let f x = x + n in f 1', '(\\(a, b) -> a + b) (n, 1)', 'twice (+ 1) n', 'fact 5', 'fib 15', 'collatz 27', 'greet text n', 'labelOf shape', 'classify n', 'classify (-n)', 'ackermann 2 3',
  ...show(['mapMaybe (\\x -> if x > 1 then Just (x * x) else Nothing) list', 'catMaybes [nothing, something]', 'isJust something', 'isNothing something', 'fmap (+ 1) something', '(+) <$> something <*> Just 1', 'something >>= \\x -> if x > 100 then Nothing else Just (x + 1)', 'listToMaybe list', 'maybeToList something', 'fromJust something', 'lefts [Left 1, Right \'a\', Left n]', 'rights [Left n, Right \'a\']', 'partitionEithers [Left n, Right \'a\']', 'swap (n, text)', 'something <|> nothing', 'nothing == something', 'compare nothing something', '(n, text) < (n, utf)', 'max (Just n) Nothing', 'do { a <- something; b <- Just 2; pure (a * b) }', 'do { x <- list; y <- [x, 0]; pure (x + y) }', 'even <$> list', 'n == 7 && dec < 5', 'not (n == 7)', 'n /= 7', '(,) n <$> something', 'void something', 'getSum (foldMap Sum list)', 'getAll (foldMap (All . even) list)', 'concat <$> mapM (const something2) [1 :: Int, 2]']),
  // records, types of one's own, classes
  'who.name', '(Cup n "c").code', '(Cup n "c").size', '(Pot "p" "l" n).code', '(Pot "p" "l" n).size', '((Pot "p" "l" n) { lid = "m" }).lid', 'who.age + 1', 'name2 who', '(who { age = 99 }).age', 'let Person { name = x } = who in x', 'case who of { Person nm _ _ | T.length nm > 2 -> nm; _ -> "short" }', 'area shape', 'sum (map area shapes)', 'describe colour', 'describe n', 'who.home.street',
  ...show(['who { age = who.age + 1 }', 'who == who', 'who < who { age = 1 }', '[minBound .. maxBound :: Colour]', 'succ Red', 'fromEnum Blue', 'compare Red Blue', 'Red == colour', 'map fst (zip shapes [1 :: Int ..])', 'maximum [Red, Blue, Green]', 'toEnum 1 :: Colour', 'Total 1 <> Total 2', 'mconcat [Total 1, Total n]', 'tree', 'depth tree', 'fmap (+ 1) tree', 'sum tree', 'toList tree', 'foldr (:) [] tree', 'maximum tree']),
  // Map and Set
  'Map.findWithDefault 0 "b" order', 'Map.size order', 'sum (Map.elems order)', 'fromMaybe 0 (Map.lookup "a" order)', 'T.intercalate "," (Map.keys order)',
  ...show(['Map.toList order', 'Map.lookup "z" order', 'Map.insert "c" 9 order', 'Map.delete "a" order', 'Map.adjust (+ 1) "a" order', 'Map.insertWith (+) "a" 5 order', 'Map.alter (const (Just 0)) "q" order', 'Map.union order (Map.fromList [("a", 100), ("y", 1)])', 'Map.unionWith (+) order order', 'Map.map (* 2) order', 'Map.filter (> 1) order', 'Map.member "a" order', 'Map.fromListWith (++) [(even x, [x]) | x <- list]', 'Map.foldr (+) 0 order', 'Map.foldrWithKey (\\k v a -> T.length k + v + a) 0 order', 'Map.mapWithKey (\\k v -> k <> tshow v) order', 'Map.lookupMin order', 'Map.lookupMax order', 'Map.partition (> 1) order', 'Map.null Map.empty', 'order Map.! "a"', 'order Map.!? "q"', 'Map.keysSet order', 'Map.unionsWith (+) [order, order]', 'Map.toDescList order', 'Map.elems (Map.mapMaybe (\\v -> if v > 1 then Just v else Nothing) order)', 'fmap negate order', 'sum order', 'Map.fromList [(x, ()) | x <- [5, 3, 9, 1 :: Int]]',
    'numbers', 'Set.toList numbers', 'Set.member 3 numbers', 'Set.insert 9 numbers', 'Set.union numbers (Set.fromList [100, 1])', 'Set.difference numbers (Set.fromList [1])', 'Set.size numbers', 'Set.map (* 2) numbers', 'Set.filter even numbers', 'Set.isSubsetOf (Set.fromList [1]) numbers', 'Set.elems (Set.delete 1 numbers)', 'Set.null Set.empty']),
  // choices
  'if n == 7 then "yes" else "no"', 'if | n > 100 -> "big" | n > 5 -> "middle" | otherwise -> "small"', 'case n of { 7 -> "seven"; _ -> "other" }', 'case text of { "Tea" -> "tea"; t | T.length t > 3 -> "long"; _ -> "?" }', 'case list of { [] -> "none"; [_] -> "one"; x : _ -> tshow x }', 'case (n, something) of { (7, Just m) | m > 1 -> tshow m; _ -> "-" }', 'case chars of { \'a\' : r -> r; _ -> "" }', 'case dec of { 2.5 -> "same"; _ -> "other" }', 'server', 'server <> " " <> tshow n', 'whole', 'whole * 2', 'doubled', 'if doubled > 10 then server else "x"',
];
// JavaScript leaves the last digit of these to the browser, and C to the system: they are compared to 15 digits
const NEARLY = new Set(show(['exp 1 :: Double', 'sin dec', 'atan2 dec 3', 'dec ** 3', 'logBase 2 8 :: Double']));
const sameNumber = (got, want, what) => {
  const [a, b] = [got, want].map(x => Number(/^<p>(-?\d+\.\d+)<\/p>$/.exec(x)?.[1] ?? NaN));
  return Math.abs(a - b) <= 1e-15 * Math.abs(b) ? check(true, what) : same(got, want, what);
};
const sameRow = (got, want, what, e) => (NEARLY.has(e) ? sameNumber : same)(got, want, what);
const MARKUP = [
  '<p>{n}{" "}{text}</p>', '<p title={text} class={if n == 7 then "on" else "off"}>x</p>', '<p hidden={n == 7}>x</p>', '<p hidden={n == 8}>x</p>', '<input type="text" value={text} disabled={n > 100} required />',
  '<input type="checkbox" checked={n == 7} />', '<a href={url}>bad</a>', '<a href={"/x?q=" <> tshow n}>ok</a>', '<img src={url} alt="" />', '<a href={dataurl}>d</a>', '<a href={tabbed}>d</a>',
  '<ul>{[ <li class={"n" <> tshow i}>{x}{if i == 0 then <b>first</b> else mempty}</li> | (i, x) <- zip [0 :: Int ..] list ]}</ul>', '<table><tbody>{map (\\x -> <tr key={x}><td>{x}</td><td>{tshow x}</td></tr>) list}</tbody></table>',
  '<p>{if n == 7 then <b>a</b> else <i>b</i>}</p>', '<p>a{nothing}b{empty}c</p>', `<p>&amp; &lt; &copy; “x” it's -- fine</p>`, '<><b>1</b><i>2</i></>', '<p style={"width:" <> tshow n <> "px"}>w</p>',
  '<select value={pick}><option value="a">A</option><option value="b">B</option></select>', '<p data-n={n} aria-hidden={n == 7}>d</p>', '<textarea value={text}></textarea>', '<p>{server}</p>', '<p tabindex={0 :: Int} lang="en">z</p>',
  '<p>{if n > 5 then <span>{[ <b>{x + n}</b> | x <- list ]}</span> else mempty}</p>', '<svg viewBox="0 0 10 10"><circle cx={n} cy="5" r="2" /></svg>', '<p>{list}</p>', '<br />', '<circle r={dec / 1000000} />', '<p title={big * big} data-x={dec / 100000}>t</p>', '<textarea rows={2 :: Int}>{n} rows</textarea>', '<details open={n > 1}><summary>s</summary>t</details>',
  '<p>{case pick of { "a" -> <b>A</b>; "b" -> <i>{n}</i>; _ -> <u>?</u> }}</p>', '<ul>{[ <li class={if pick == nm then "on" else ""}>{nm}</li> | nm <- names ]}</ul>', '<ul>{[ <li>{p.name} {n}{if p.age > 40 then <b>old</b> else mempty}</li> | p <- people ]}</ul>', '<Tag label={server}><i>in</i></Tag>', '<ul>{[ <li><Tag label={nm}>{nm}</Tag></li> | nm <- names ]}</ul>',
  '<p>{badge "b" n}</p>', '<p>{when\' (n > 3) <b>x</b>}</p>', '<p>{foldMap (\\x -> <i>{x}</i>) list}</p>', '<p>{mconcat [ <i>{x}</i> | x <- list ]}</p>', '<p>{maybe mempty (\\x -> <b>{x}</b>) something}</p>', '<p>{raw}</p>',
];

const HEAD = `module Ui.Pages.Index where

import Control.Applicative ((<|>))
import App.Two
import Data.Char
import Data.Either
import Data.Foldable (toList)
import Data.Function (on)
import Data.List
import Data.Maybe
import Data.Monoid (All (..), Sum (..))
import Data.Ord
import Data.Tuple (swap)

data Home = Home { street :: Text, number :: Int } deriving (Show, Eq, Ord)
data Person = Person { name :: Text, age :: Int, home :: Home } deriving (Show, Eq, Ord)
data Shape = Circle Double | Rect { width :: Double, height :: Double } | Dot deriving (Show, Eq)
data Colour = Red | Green | Blue deriving (Show, Eq, Ord, Enum, Bounded)
data Pair = Pair Int Int deriving (Show, Eq)
data Op = Int :*: Op | End Int deriving (Show, Eq)
infixr 5 :*:
newtype Neg = Neg Int deriving (Show, Eq)
newtype Total = Total Int deriving (Show, Eq)
instance Semigroup Total where Total a <> Total b = Total (a + b)
instance Monoid Total where mempty = Total 0
data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Show, Eq, Functor, Foldable)
instance Num Op where { fromInteger = End . fromInteger; (+) = const; (*) = const; abs = id; signum = id; negate = id }

class Describe a where
  describe :: a -> Text
  describe _ = "a thing"
  shout :: a -> Text
  shout = T.toUpper . describe
instance Describe Colour where describe c = "colour " <> tshow c
instance Describe Int

depth :: Tree a -> Int
depth Leaf = 0
depth (Node l _ r) = 1 + max (depth l) (depth r)

area :: Shape -> Double
area = \\case
  Circle r -> pi * r * r
  Rect { width = w, height = h } -> w * h
  Dot -> 0

labelOf :: Shape -> Text
labelOf Dot = "dot"
labelOf (Circle r) | r > 10 = "big circle"
                   | r > 1, let d = r * 2, d > 3 = "circle of " <> showNumber d
labelOf _ = "shape"

classify :: Int -> Text
classify n
  | n < 0 = "negative " <> rest
  | n == 0 = "zero"
  | otherwise = "positive " <> rest
  where rest = tshow (abs n) <> suffix
        suffix = if even n then " even" else " odd"

name2 :: Person -> Text
name2 Person { name, age } = name <> tshow age

twice :: (a -> a) -> a -> a
twice f = f . f

fact :: Integer -> Integer
fact 0 = 1
fact n = n * fact (n - 1)

fib :: Int -> Int
fib n = go n 0 1 where
  go 0 a _ = a
  go k a b = go (k - 1) b (a + b)

collatz :: Int -> Int
collatz 1 = 0
collatz n | even n = 1 + collatz (n \`div\` 2)
          | otherwise = 1 + collatz (3 * n + 1)

ackermann :: Int -> Int -> Int
ackermann 0 n = n + 1
ackermann m 0 = ackermann (m - 1) 1
ackermann m n = ackermann (m - 1) (ackermann m (n - 1))

greet :: Text -> Int -> Text
greet name times = name <> ", " <> tshow times <> " times"

orElse :: Bool -> Text -> Text
orElse ok name = if ok then name <> " ok" else name <> " wrong"

badge :: Text -> Int -> Html
badge c n = <span class={c}>{n}</span>

when' :: Bool -> Html -> Html
when' c h = if c then h else mempty

raw :: Html
raw = unsafeHtml "<em>raw</em> &amp; so on"

tag :: Text -> Html -> Component
tag label children = return <span class="tag">{label}{children}</span>
`;
const STATE = `
  shown <- state True
  text <- state "Tea & <b>cup</b>"
  utf <- state "ñandú café 😀"
  empty <- state ""
  blank <- state "  a b\\t "
  n <- state 7
  dec <- state 2.5
  neg <- state (-3.5)
  tiny <- state 0.000001
  huge <- state 1.0e21
  big <- state 123456789012345
  huge2 <- state (123456789012345678901234567890 :: Integer)
  nothing <- state (Nothing :: Maybe Int)
  something <- state (Just 41 :: Maybe Int)
  something2 <- state (Just [1, 2] :: Maybe [Int])
  url <- state "javascript:alert(1)"
  tabbed <- state "\\1java\\tscript:alert(1)"
  dataurl <- state "data:text/html,<script>1</script>"
  pick <- state "b"
  list <- state [3, 1, 2 :: Int]
  many <- state ["c", "a", "b<" :: Text]
  chars <- state ("abc" :: String)
  who <- state (Person "Ada" 36 (Home "Main <St>" 5))
  shape <- state (Circle 2.5)
  shapes <- state [Circle 1, Rect 2 3.5, Dot]
  colour <- state Green
  order <- state (Map.fromList [("b", 1), ("a", 5), ("10", 3)] :: Map Text Int)
  numbers <- state (Set.fromList [3, 1, 2 :: Int])
  let server = "from <C>" :: Text
      whole = 12.0 :: Double
      doubled = n * 2
      names = ["a", "b", "c<"] :: [Text]
      people = [Person "Ada" 36 (Home "x" 1), Person "Bo & Co" 41 (Home "y" 2)]
      tree = Node (Node Leaf 1 Leaf) n (Node Leaf 9 Leaf)`;

const NEXT = '<button onClick={n =: (if n == 2 then 0 else n + 1)}>next</button>';
const VIEWS = {
  Computed: ['  let t = n * 10', `<div>{t} {if t > 5 then "big" else "small" :: Text}${NEXT}</div>`],
  Chain: ['  let a = n + 1\n      b = a * a', `<div class={"c" <> tshow b}>{a}/{b}${NEXT}</div>`],
  Picked: ['  let t | n == 0 = "none"\n        | n == 1 = "one"\n        | otherwise = "many" :: Text', `<div class={t}>{t}${NEXT}</div>`],
  Matched: ['  let t = case n of { 0 -> "zero"; 1 -> "one"; _ -> "more" } :: Text', `<div>{t}${NEXT}</div>`],
  Nested: ['', `<div>{if n == 0 then <p>{if n == 0 then <b>in</b> else <i>out</i>}</p> else <u>{"n" <> tshow n}</u>}${NEXT}</div>`],
  Nothing: ['', `<div>{if n == 2 then <b>two</b> else mempty}${NEXT}</div>`],
  Fragment: ['', `<><i>{n}</i>${NEXT}</>`],
  Rows: ['  let rows = [10, 20, 30]', `<ul>{[ <li class={if n * 10 == x then "on" else ""}>{x}</li> | x <- rows ]}<li>${NEXT}</li></ul>`],
  Listed: ['  l <- state [0, 1, 2]', `<ul>{[ <li key={x}>{x}</li> | x <- l, x <= n ]}<li>${NEXT}</li></ul>`],
  Local: ['', `<div>{let half = fromIntegral n / 2 :: Double in <b>{half}</b>}${NEXT}</div>`],
  Handler: ['  let go by = n =: (n + by) `mod` 3', '<div>{n}<button onClick={go 1}>next</button></div>'],
  Do: ['  other <- state 0', '<div>{n}/{other}<button onClick={do { let { m = (n + 1) `mod` 3 }; when (m == 0) (other =: 0); n =: m; other =: m * 2 }}>next</button></div>'],
};

const dir = app('same', {
  // two records with the same field, at another place
  'app/two.lynh': 'module App.Two where\ndata Cup = Cup { size :: Int, code :: Text } deriving (Show, Eq)\ndata Pot = Pot { code, lid :: Text, size :: Int } deriving (Show, Eq)\n',
  'ui/pages/index.lynh': `${HEAD}
-- @Page "/"
home' :: Component
home' = do${STATE}
  return
    <main>
      <button id="toggle" onClick={shown =: not shown}>toggle</button>
      <div id="all">
${[...EXPRESSIONS.map(e => `<p>{${e[0] === '-' ? ' ' : ''}${e}}</p>`), ...MARKUP.map(m => `<section>${m}</section>`)].map((m, i) => `        <div id="r${i}">{if shown then ${m} else mempty}</div>`).join('\n')}
      </div>
    </main>
`,
  'ui/pages/views.lynh': `module Ui.Pages.Views where

${Object.entries(VIEWS).map(([v, [vars, markup]]) => `v${v} :: Component\nv${v} = do\n  start <- Http.query "n"\n  n <- state (fromMaybe 0 (readText start) :: Int)\n${vars}\n  return ${markup}\n`).join('\n')}
-- @Page "/views"
views :: Component
views = return
  <main>${Object.keys(VIEWS).map(v => `<section id="${v}"><V${v} /></section>`).join('\n')}</main>
`,
});

const s = await serve(dir);
const p = await open(s, '/');
const rows = () => [...EXPRESSIONS, ...MARKUP].map((_, i) => p.bare(p.find(`#r${i}`)));
// (the HTML as it came: the browser may have drawn a part again before one looks)
const plain = new JSDOM((await ask(s, '/')).text.replace(/<!--[^]*?-->/g, '')).window.document;
const drawn = [...EXPRESSIONS, ...MARKUP].map((_, i) => p.bare(plain.querySelector(`#r${i}`)));
[...EXPRESSIONS, ...MARKUP].forEach((e, i) => sameRow(rows()[i], drawn[i], `the page once it runs: ${e}`, e));
same(p.errors, [], 'no errors in the browser');
same(drawn.length, EXPRESSIONS.length + MARKUP.length, 'the server draws every row');
await p.click('#toggle');
same(rows().filter(x => x !== ''), [], 'the parts go away');
await p.click('#toggle');
const again = rows();
[...EXPRESSIONS, ...MARKUP].forEach((e, i) => sameRow(again[i], drawn[i], `the browser draws what the server drew: ${e}`, e));
if (process.env.SHOW) [...EXPRESSIONS, ...MARKUP].forEach((e, i) => console.log(`${e.padEnd(60)} ${drawn[i]}`));
const block = at => { const m = /rendering block (\d+) failed: ([^]*)/.exec(at); return m ? `${[...EXPRESSIONS, ...MARKUP][m[1] - 1]}: ${m[2].slice(0, 300)}` : at; };
same(p.errors.map(block), [], 'no errors in the browser');
p.close();

const byServer = [];
for (const n of [0, 1, 2]) { const q = await open(s, `/views?n=${n}`); byServer.push(Object.fromEntries([...new JSDOM((await ask(s, `/views?n=${n}`)).text.replace(/<!--[^]*?-->/g, '')).window.document.querySelectorAll('main > section')].map(e => [e.id, q.bare(e)]))); q.close(); }
const q = await open(s, '/views?n=0');
for (const v of Object.keys(VIEWS)) {
  check(new Set(byServer.map(x => x[v])).size > 1, `${v} changes with the state`);
  for (const n of [1, 2, 0]) { await q.click(`#${v} button`); if (v !== 'Do') same(q.bare(q.find(`#${v}`)), byServer[n][v], `${v} with ${n}, reached in the browser`); else same(q.text(`#${v} div`).replace('next', ''), `${n}/${n * 2}`, `${v} with ${n}`); }
}
same(q.errors, [], 'no errors in the browser');
q.close();
await s.stop();
done('same on both sides');
