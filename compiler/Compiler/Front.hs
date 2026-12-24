{-# LANGUAGE FieldSelectors #-}
-- | Reads a .lynh file: finds the markup in the Haskell and writes it as Haskell, in the same lines and with marks for
-- the columns, so that every place that GHC names is the place in the file. And lists what stands at the left edge.
module Compiler.Front
  ( Front (..), Tok (..), Kind (..), Pos (..), Problem (..), TagUse (..), front
  ) where

import Control.Monad
import Control.Monad.State.Strict
import Data.Char
import Data.List

data Pos = Pos { line, col :: !Int } deriving (Eq, Ord, Show)

data Problem = Problem { at :: Pos, code :: String, message :: String } deriving (Eq, Show)

data Kind = KName | KKeyword | KOp | KNumber | KText | KOpen | KClose | KComment | KMarkup | KPragma
  deriving (Eq, Show)
data Tok = Tok { pos :: Pos, kind :: Kind, text :: String } deriving (Eq, Show)

-- | <Row item={i}>: what is given, as Haskell; the compiler puts it in the order of the function's parameters
data TagUse = TagUse { tagPos :: Pos, tagName :: String, given :: [(String, Pos, String)], inside :: Maybe String }

data Front = Front { toks :: [Tok], body :: String, problems :: [Problem], tags :: [String], places :: [TagUse] }

data S = S { counter :: !Int, out :: [Tok], found :: [Problem], used :: [TagUse] }
type M = StateT S (Either Problem)
type In = (Pos, String)

-- | component: how a component's tag is written as Haskell, or what is wrong with it
front :: (TagUse -> Either Problem String) -> String -> Front
front component src = case runStateT (codeUntil component False (Pos 1 1, src)) (S 0 [] [] []) of
  Left p -> Front [] src [p] [] []
  Right ((o, _), s) -> Front (reverse (out s)) (o "") (reverse (found s)) (nub (map tagName (reverse (used s)))) (reverse (used s))

type D = String -> String

stop :: Pos -> String -> M a
stop p m = lift (Left (Problem p "MARKUP" m))

adv :: Pos -> Char -> Pos
adv (Pos l _) '\n' = Pos (l + 1) 1
adv (Pos l c) '\t' = Pos l (((c - 1) `div` 8 + 1) * 8 + 1)
adv (Pos l c) _ = Pos l (c + 1)

advs :: Pos -> String -> Pos
advs = foldl' adv

keywords :: [String]
keywords = ["case", "class", "data", "default", "deriving", "do", "else", "foreign", "if", "import", "in", "infix", "infixl", "infixr", "instance", "let", "mdo", "module", "newtype", "of", "then", "type", "where", "_"]

symbol :: Char -> Bool
symbol c = c `elem` "!#$%&*+./<=>?@\\^|-~:" || (c > '\x7f' && (isSymbol c || isPunctuation c))

nameChar :: Char -> Bool
nameChar c = isAlphaNum c || c == '_' || c == '\''

-- | Haskell up to the end, or up to the } that closes {expression} in markup
codeUntil :: (TagUse -> Either Problem String) -> Bool -> In -> M (D, In)
codeUntil component inBraces start0 = go False (0 :: Int) id start0
  where
    begin = fst start0
    tok p k t = modify' (\s -> s { out = Tok p k t : out s })
    -- operand: did something stand before that a "<" could compare?
    go operand depth o (p, s) = case s of
      [] | inBraces -> stop begin "The { here has no }"
         | otherwise -> pure (o, (p, s))
      ' ' : r -> go operand depth (o . (' ' :)) (adv p ' ', r)
      '\t' : r -> go operand depth (o . ('\t' :)) (adv p '\t', r)
      '\r' : r -> go operand depth o (p, r)
      '\n' : r -> go operand depth (o . ('\n' :)) (adv p '\n', r)
      '-' : '-' : _ | (dashes, r) <- span (== '-') s, not (startsWith symbol r) ->
        let (rest, r') = break (== '\n') r in do
          tok p KComment (dashes ++ rest)
          go operand depth (o . (dashes ++) . (rest ++)) (advs p (dashes ++ rest), r')
      '{' : '-' : _ -> do
        (c, i) <- comment p s
        tok p (if "{-#" `isPrefixOf` c then KPragma else KComment) c
        go operand depth (o . (c ++)) i
      '"' : _ -> do
        (t, i) <- string p s
        tok p KText t
        go True depth (o . (t ++)) i
      '\'' : r | Just n <- charEnd r -> let t = '\'' : take n r in tok p KText t >> go True depth (o . (t ++)) (advs p t, drop n r)
      '\'' : r -> go operand depth (o . ('\'' :)) (adv p '\'', r)
      '}' : r | inBraces && depth == 0 -> pure (o, (p, s))
              | otherwise -> tok p KClose "}" >> go True (depth - 1) (o . ('}' :)) (adv p '}', r)
      '{' : r -> tok p KOpen "{" >> go False (depth + 1) (o . ('{' :)) (adv p '{', r)
      c : r | c `elem` "([" -> tok p KOpen [c] >> go False depth (o . (c :)) (adv p c, r)
            | c `elem` ")]" -> tok p KClose [c] >> go True depth (o . (c :)) (adv p c, r)
            | c `elem` ",;`" -> tok p KOp [c] >> go False depth (o . (c :)) (adv p c, r)
      '<' : _ | isTag operand p s -> do
        tok p KMarkup ""
        (m, i@(p', _)) <- markup component (p, s)
        go True depth (o . (m ++) . (columnAt p' ++)) i
      c : _ | isDigit c -> let (t, r) = number s in tok p KNumber t >> go True depth (o . (t ++)) (advs p t, r)
            | isAlpha c || c == '_' ->
                let (t, r) = name s
                    key = t `elem` keywords
                in tok p (if key then KKeyword else KName) t >> go (not key && t `notElem` ["return", "pure"] || t == "_") depth (o . (t ++)) (advs p t, r)
            | symbol c ->
                let (t0, _) = span symbol s
                    t = cut t0
                in tok p KOp t >> go False depth (o . (t ++)) (advs p t, drop (length t) s)
            | otherwise -> go False depth (o . (c :)) (adv p c, drop 1 s)
    -- "=<b>": the markup begins inside of what looks like one operator
    cut t = case [n | n <- [1 .. length t - 1], t !! n == '<', n == length t - 1] of
      n : _ | drop 0 t /= "<<", take n t `elem` ["=", "->", "|", "$", "&&", "||", ":", "++", "\\", "."] -> take n t
      _ -> t
    startsWith f = \case { c : _ -> f c; _ -> False }
    isTag operand p s = case drop 1 s of
      '>' : r -> not operand && case r of { '\n' : _ -> True; '<' : _ -> True; '{' : _ -> True; _ -> False } && p >= begin
      c : _ | isAlpha c -> not operand || looksLikeTag (drop 1 s)
      _ -> False
    -- after a value: "return <p>" is markup, "a <b" isn't
    looksLikeTag s =
      let (_, r) = span (\c -> isAlphaNum c || c `elem` "-_.:") s in case r of
        '>' : _ -> True
        '/' : '>' : _ -> True
        c : _ | isSpace c -> case dropWhile isSpace r of
          '>' : _ -> True
          '/' : '>' : _ -> True
          r'@(d : _) | isAlpha d -> let (_, r2) = span (\x -> isAlphaNum x || x `elem` "-_:") r' in case r2 of
            '=' : '"' : _ -> True
            '=' : '{' : _ -> True
            '>' : _ -> True
            ' ' : '/' : '>' : _ -> True
            '/' : '>' : _ -> True
            _ -> False
          _ -> False
        _ -> False

columnAt :: Pos -> String
columnAt p = "{-# COLUMN " ++ show (col p) ++ " #-}"

comment :: Pos -> String -> M (String, In)
comment p0 = go (0 :: Int) id p0
  where
    go n o p = \case
      '{' : '-' : r -> go (n + 1) (o . ("{-" ++)) (advs p "{-") r
      '-' : '}' : r | n == 1 -> pure (o "-}", (advs p "-}", r))
                    | otherwise -> go (n - 1) (o . ("-}" ++)) (advs p "-}") r
      c : r -> go n (o . (c :)) (adv p c) r
      [] -> stop p0 "This comment has no -} (a hole that begins with a minus has a blank before it: { -n})"

string :: Pos -> String -> M (String, In)
string p0 s0 = go ('"' :) (adv p0 '"') (drop 1 s0)
  where
    go o p = \case
      '"' : r -> pure (o "\"", (adv p '"', r))
      '\\' : c : r | isSpace c -> let (g, r') = break (== '\\') (c : r) in go (o . ('\\' :) . (g ++) . (take 1 r' ++)) (advs p ('\\' : g ++ take 1 r')) (drop 1 r')
                   | otherwise -> go (o . ('\\' :) . (c :)) (advs p ['\\', c]) r
      c : r | c /= '\n' -> go (o . (c :)) (adv p c) r
      _ -> stop p0 "This text has no closing \""

-- | how long a character literal is after its first '
charEnd :: String -> Maybe Int
charEnd = \case
  '\\' : c : r -> (\n -> n + 3) <$> elemIndex '\'' (take 8 (if c == '\'' then ' ' : drop 0 r else r)) >>= \n -> Just (if c == '\'' then 3 else n)
  c : '\'' : _ | c /= '\'' -> Just 2
  _ -> Nothing

number :: String -> (String, String)
number s = case s of
  '0' : x : r | x `elem` "xXbBoO", (d, r') <- span isHexDigit r, not (null d) -> ('0' : x : d, r')
  _ -> let (a, r) = span digit s
           (b, r1) = case r of { '.' : d : _ | isDigit d -> let (f, q) = span digit (drop 1 r) in ('.' : f, q); _ -> ("", r) }
           (e, r2) = case r1 of
             x : d : _ | x `elem` "eE", isDigit d -> let (f, q) = span isDigit (drop 1 r1) in (x : f, q)
             x : g : d : _ | x `elem` "eE", g `elem` "+-", isDigit d -> let (f, q) = span isDigit (drop 2 r1) in (x : g : f, q)
             _ -> ("", r1)
       in (a ++ b ++ e, r2)
  where digit c = isDigit c || c == '_'

-- | an identifier with its module: T.toUpper, item.name stays three
name :: String -> (String, String)
name s = let (a, r) = span nameChar s in case r of
  '.' : c : _ | startsUpper a, isAlpha c || c == '_' -> let (b, r') = name (drop 1 r) in (a ++ "." ++ b, r')
  _ -> (a, r)
  where startsUpper = \case { c : _ -> isUpper c; _ -> False }

-- ------------------------------------------------------------------------------------------------ markup

fresh :: M Int
fresh = state (\s -> (counter s + 1, s { counter = counter s + 1 }))

-- | Lines that are only in the markup, where Haskell's layout doesn't see them
lineMarks :: Pos -> Pos -> String
lineMarks a b | line b > line a = "{-" ++ replicate (line b - line a) '\n' ++ "-}"
              | otherwise = ""

spaces :: In -> In
spaces (p, s) = let (a, r) = span isSpace s in case r of
  '{' : '-' : _ | Right ((_, i), _) <- runStateT (comment (advs p a) r) (S 0 [] [] []) -> spaces i
  _ -> (advs p a, r)

tagChar :: Char -> Bool
tagChar c = isAlphaNum c || c `elem` "-_.:"

markup :: (TagUse -> Either Problem String) -> In -> M (String, In)
markup component (p0, s0) = case drop 1 s0 of
  '>' : r -> do
    (kids, i) <- children component p0 "" (advs p0 "<>", r)
    pure ("(Lyn_.many [" ++ kids ++ "])", i)
  s1 -> do
    n <- fresh
    let (tag, r) = span tagChar s1
        isComp = case tag of { c : _ -> isUpper c; _ -> False }
    (as, selfClosed, i1@(p1, _)) <- attributes component (advs p0 ('<' : tag), r) []
    (kids, i2) <- if selfClosed || (not isComp && map toLower tag `elem` voids) then pure (Nothing, i1) else do
      (k, i) <- children component p0 tag i1
      pure (Just k, i)
    if isComp
      then do
        let use = TagUse p0 tag [(k, p, e) | (k, p, e, _) <- as] ((\k -> "(Lyn_.many [" ++ k ++ "])") <$> kids)
        modify' (\s -> s { used = use : used s })
        case component use of
          Left e -> lift (Left e)
          Right h -> pure (h ++ lineMarks p0 (Pos (line p1 - sum [newlines e | (_, _, e, _) <- as]) 1) ++ "", i2)
      else do
        let one (k, _, e, isText)
              | k == "key" = "Lyn_.keyed (" ++ e ++ ")"
              | Just ev <- event k = "Lyn_.on " ++ show ev ++ " (" ++ e ++ ")"
              | isText = "Lyn_.sattr " ++ show (attrName k) ++ " " ++ e
              | otherwise = "Lyn_.attr " ++ show (attrName k) ++ " (" ++ e ++ ")"
        pure ("(Lyn_.el " ++ show n ++ " " ++ show tag ++ " [" ++ intercalate "," (map one as) ++ "] [" ++ maybe "" id kids ++ "])", i2)
  where newlines = length . filter (== '\n')

voids :: [String]
voids = ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "param", "source", "track", "wbr"]

event :: String -> Maybe String
event = \case
  "onDoubleClick" -> Just "dblclick"
  'o' : 'n' : c : r | isUpper c -> Just (map toLower (c : r))
  _ -> Nothing

attrName :: String -> String
attrName = \case { "className" -> "class"; "htmlFor" -> "for"; k -> k }

type AttrIn = (String, Pos, String, Bool)

-- | The attributes, each with the lines before it, and whether the tag ended with />
attributes :: (TagUse -> Either Problem String) -> In -> [AttrIn] -> M ([AttrIn], Bool, In)
attributes component i0 acc = do
  let (p, s) = spaces i0
      gap = lineMarks (fst i0) p
      done closed i' = pure (addGap gap (reverse acc), closed, i')
  case s of
    '/' : '>' : r -> done True (advs p "/>", r)
    '>' : r -> done False (adv p '>', r)
    c : _ | isAlpha c || c == '_' -> do
      let (k, r) = span tagChar s
          p1 = advs p k
      when (k `elem` [x | (x, _, _, _) <- acc]) $ stop p ("The attribute " ++ k ++ " is there twice")
      case r of
        '=' : '"' : r1 -> do
          let (v, r2) = break (== '"') r1
          when (null r2) $ stop (adv p1 '=') "This value has no closing \""
          let p2 = advs p1 ("=\"" ++ v ++ "\"")
          case event k of
            Just _ -> stop p (k ++ " takes an action in braces: " ++ k ++ "={count =: 0}")
            Nothing -> attributes component (p2, drop 1 r2) ((k, p, gap ++ show (entities v) ++ lineMarks p1 p2, True) : acc)
        '=' : '{' : r1 -> do
          let pe = advs p1 "={"
          (e, (p2, r2)) <- codeUntil component True (pe, r1)
          let t = e ""
          when (all isSpace t) $ stop pe ("There is nothing in the braces of " ++ k)
          attributes component (adv p2 '}', drop 1 r2) ((k, p, gap ++ columnAt pe ++ t, False) : acc)
        '=' : _ -> stop (adv p1 '=') ("The value of " ++ k ++ " stands in \"...\" or in {...}")
        _ | Just _ <- event k -> stop p (k ++ " needs an action: " ++ k ++ "={...}")
          | otherwise -> attributes component (p1, r) ((k, p, gap ++ "True", False) : acc)
    [] -> stop p "This tag has no >"
    c : _ -> stop p ("This can't stand in a tag: " ++ [c])
  where
    addGap "" as = as
    addGap g as = case reverse as of { (k, p, e, t) : r -> reverse ((k, p, e ++ g, t) : r); [] -> [] }

-- | What stands between <tag> and </tag>
children :: (TagUse -> Either Problem String) -> Pos -> String -> In -> M (String, In)
children component p0 tag = go []
  where
    put acc = \case { "" -> acc; x -> x : acc }
    go acc (p, s) = case s of
      '<' : '/' : r -> do
        let (t, r1) = span tagChar r
            (sp, r2) = span isSpace r1
        case r2 of
          '>' : r3 | t == tag -> pure (join' (reverse acc), (advs p ("</" ++ t ++ sp ++ ">"), r3))
                   | otherwise -> stop p ("</" ++ t ++ "> closes nothing here: <" ++ tag ++ "> of line " ++ show (line p0) ++ " is still open")
          _ -> stop p "This closing tag has no >"
      '<' : '!' : '-' : '-' : r -> skipTo "-->" acc p "<!--" r
      '<' : c : _ | isAlpha c || c == '>' -> do
        (m, i@(_, _)) <- markup component (p, s)
        go (put acc m) i
      '{' : '-' : _ -> do { (c, i@(p1, _)) <- comment p s; let { _ = c }; go (gap acc p p1) i }
      '{' : '/' : '*' : r -> skipTo "*/}" acc p "{/*" r
      '{' : r -> do
        (e, (p1, r1)) <- codeUntil component True (adv p '{', r)
        let t = e ""
        if all isSpace t then go (gap acc p p1) (adv p1 '}', drop 1 r1)
          else go (put acc ("Lyn_.hole (" ++ columnAt (adv p '{') ++ t ++ ")")) (adv p1 '}', drop 1 r1)
      [] -> stop p0 (if null tag then "This <> has no </>" else "<" ++ tag ++ "> has no </" ++ tag ++ ">")
      _ -> do
        let (t, r) = textRun s
            p1 = advs p t
            shown = tidy (null acc) (case r of { '<' : '/' : _ -> True; _ -> False }) t
        go (gap (if null shown then acc else put acc ("Lyn_.txt " ++ show (entities shown))) p p1) (p1, r)
    gap acc a b = case lineMarks a b of { "" -> acc; g -> case acc of { x : xs -> (x ++ g) : xs; [] -> ["\0" ++ g] } }
    -- the first piece may be only lines
    join' = \case
      ('\0' : g) : xs -> g ++ intercalate "," xs
      xs -> intercalate "," xs
    skipTo end acc p opening r = case breakOn end r of
      Nothing -> stop p "This comment doesn't end"
      Just (c, r') -> let p1 = advs p (opening ++ c ++ end) in go (gap acc p p1) (p1, r')
    textRun s = let (a, r) = break (`elem` "<{") s in case r of
      '<' : c : _ | not (isAlpha c), c `notElem` "/>!" -> let (b, r') = textRun (drop 1 r) in (a ++ "<" ++ b, r')
      _ -> (a, r)

breakOn :: String -> String -> Maybe (String, String)
breakOn end = go ""
  where go acc s | end `isPrefixOf` s = Just (reverse acc, drop (length end) s)
        go acc (c : r) = go (c : acc) r
        go _ [] = Nothing

-- | Text between tags: a line break with the spaces around it is nothing at the ends, and one space between words
tidy :: Bool -> Bool -> String -> String
tidy _ _ t = case lines' t of
  [one] -> one
  ls -> let n = length ls
            trimmed = [ (if i > 0 then dropWhile blank else id) ((if i < n - 1 then dropWhileEnd blank else id) l) | (i, l) <- zip [0 ..] ls ]
        in intercalate " " (filter (not . null) trimmed)
  where blank c = c == ' ' || c == '\t' || c == '\r'
        lines' s = case break (== '\n') s of { (a, _ : r) -> a : lines' r; (a, []) -> [a] }

entities :: String -> String
entities = \case
  '&' : r | (n, ';' : r') <- span (\c -> isAlphaNum c || c == '#') r, Just c <- entity n -> c : entities r'
  c : r -> c : entities r
  [] -> []
  where
    entity n = case n of
      '#' : x : h | x `elem` "xX", not (null h), all isHexDigit h, length h <= 6 -> char (foldl' (\a d -> a * 16 + digitToInt d) 0 h)
      '#' : d | not (null d), all isDigit d, length d <= 7 -> char (foldl' (\a c -> a * 10 + digitToInt c) 0 d)
      _ -> lookup n known
    char x | x > 0 && x <= 0x10FFFF && not (x >= 0xD800 && x < 0xE000) = Just (chr x)
           | otherwise = Just '\xFFFD'
    known = [("amp", '&'), ("lt", '<'), ("gt", '>'), ("quot", '"'), ("apos", '\''), ("nbsp", '\160'), ("copy", '©'), ("reg", '®'), ("trade", '™'), ("hellip", '…'), ("mdash", '—'), ("ndash", '–'), ("times", '×'), ("larr", '←'), ("rarr", '→'), ("uarr", '↑'), ("darr", '↓'), ("bull", '•'), ("middot", '·'), ("laquo", '«'), ("raquo", '»'), ("euro", '€'), ("pound", '£'), ("deg", '°'), ("check", '✓'), ("minus", '−'), ("plusmn", '±'), ("divide", '÷'), ("sect", '§'), ("para", '¶'), ("lsquo", '‘'), ("rsquo", '’'), ("ldquo", '“'), ("rdquo", '”')]
