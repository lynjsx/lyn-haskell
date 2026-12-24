{-# LANGUAGE OverloadedStrings #-}
-- | JSON, as it goes between the app, the server and the browser. Whole numbers stay exact: one that a number of
-- JavaScript can't hold goes as text ('Lyn.Wire').
module Lyn.Json
  ( Json (..), encode, encodeText, encodeForScript, decode, field, jsonNumber
  ) where

import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Char (chr, digitToInt, isDigit, isHexDigit, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Numeric (showHex)

data Json
  = JNull
  | JBool !Bool
  | JInt !Integer
  | JNum !Double
  | JText !Text
  | JList [Json]
  | JObject [(Text, Json)]   -- ^ the keys keep their order
  deriving (Eq, Show)

field :: Text -> Json -> Maybe Json
field k (JObject kvs) = lookup k kvs
field _ _ = Nothing

encode :: Json -> ByteString
encode = L.toStrict . B.toLazyByteString . build False

encodeText :: Json -> Text
encodeText = T.decodeUtf8 . encode

-- | The same for the inside of a script element
encodeForScript :: Json -> Text
encodeForScript = T.decodeUtf8 . L.toStrict . B.toLazyByteString . build True

build :: Bool -> Json -> B.Builder
build safe = go
  where
    go = \case
      JNull -> "null"
      JBool b -> if b then "true" else "false"
      JInt i -> B.integerDec i
      JNum d -> B.stringUtf8 (jsonNumber d)
      JText t -> str t
      JList xs -> "[" <> sep (map go xs) <> "]"
      JObject kvs -> "{" <> sep [str k <> ":" <> go v | (k, v) <- kvs] <> "}"
    sep [] = mempty
    sep (x : xs) = x <> mconcat ["," <> y | y <- xs]
    str t = "\"" <> pieces t <> "\""
    pieces t = case T.span plain t of
      (a, b) -> B.byteString (T.encodeUtf8 a) <> case T.uncons b of
        Nothing -> mempty
        Just (c, rest) -> esc c <> pieces rest
    plain c = c >= ' ' && c /= '"' && c /= '\\' && c /= '\x2028' && c /= '\x2029' && not (safe && (c == '<' || c == '>' || c == '&'))
    esc = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      c -> let h = showHex (ord c) "" in B.stringUtf8 ("\\u" ++ replicate (4 - length h) '0' ++ h)

-- | A number as JSON has it: 2, 0.25, 1.0e-9; null for what is no number
jsonNumber :: Double -> String
jsonNumber d
  | isNaN d || isInfinite d = "null"
  | d == 0 = "0"
  | abs d < 9007199254740992, d == fromInteger r = show r
  | otherwise = show d
  where r = truncate d :: Integer

decode :: Text -> Either Text Json
decode input = case value 0 (T.dropWhile ws input) of
  Left e -> Left e
  Right (v, rest) | T.all ws rest -> Right v
                  | otherwise -> Left "there is something after the end of the JSON"

type P a = Either Text (a, Text)

ws :: Char -> Bool
ws c = c == ' ' || c == '\n' || c == '\t' || c == '\r'

value :: Int -> Text -> P Json
value depth t
  | depth > 200 = Left "the JSON is nested too deeply"
  | otherwise = case T.uncons t of
      Nothing -> Left "the JSON ends too early"
      Just ('{', r) -> object (T.dropWhile ws r)
      Just ('[', r) -> list (T.dropWhile ws r)
      Just ('"', r) -> do { (s, r') <- string r; Right (JText s, r') }
      Just (c, _)
        | c == '-' || isDigit c -> number t
        | Just r <- T.stripPrefix "true" t -> Right (JBool True, r)
        | Just r <- T.stripPrefix "false" t -> Right (JBool False, r)
        | Just r <- T.stripPrefix "null" t -> Right (JNull, r)
      _ -> Left "this isn't JSON"
  where
    skip = T.dropWhile ws
    list r | Just r' <- T.stripPrefix "]" r = Right (JList [], r')
           | otherwise = items [] r
    items acc r = do
      (v, r1) <- value (depth + 1) (skip r)
      case T.uncons (skip r1) of
        Just (',', r2) -> items (v : acc) r2
        Just (']', r2) -> Right (JList (reverse (v : acc)), r2)
        _ -> Left "a list in the JSON doesn't end"
    object r | Just r' <- T.stripPrefix "}" r = Right (JObject [], r')
             | otherwise = pairs [] r
    pairs acc r = case T.uncons (skip r) of
      Just ('"', r0) -> do
        (k, r1) <- string r0
        case T.uncons (skip r1) of
          Just (':', r2) -> do
            (v, r3) <- value (depth + 1) (skip r2)
            case T.uncons (skip r3) of
              Just (',', r4) -> pairs ((k, v) : acc) r4
              Just ('}', r4) -> Right (JObject (reverse ((k, v) : acc)), r4)
              _ -> Left "an object in the JSON doesn't end"
          _ -> Left "a key in the JSON has no value"
      _ -> Left "an object in the JSON has something that is no key"

number :: Text -> P Json
number t
  | T.null whole = Left "this isn't a number"
  | T.null fracPart && T.null expPart = Right (JInt (sign (digits whole)), rest)
  | otherwise = case reads (T.unpack (whole <> (if T.length fracPart > 1 then fracPart else ".0") <> expPart)) of
      [(d, "")] -> Right (JNum (if neg then negate d else d), rest)
      _ -> Left "this isn't a number"
  where
    (neg, t1) = case T.stripPrefix "-" t of { Just r -> (True, r); Nothing -> (False, t) }
    (whole, t2) = T.span isDigit t1
    (fracPart, t3) = case T.uncons t2 of
      Just ('.', r) -> let (f, r') = T.span isDigit r in (T.cons '.' f, r')
      _ -> ("", t2)
    (expPart, rest) = case T.uncons t3 of
      Just (e, r) | e == 'e' || e == 'E' ->
        let (s, r1) = case T.uncons r of { Just ('+', q) -> ("", q); Just ('-', q) -> ("-", q); _ -> ("", r) }
            (n, r2) = T.span isDigit r1
        in ("e" <> s <> T.takeEnd 4 n, r2)
      _ -> ("", t3)
    sign n = if neg then negate n else n
    digits = T.foldl' (\a c -> a * 10 + toInteger (digitToInt c)) 0

string :: Text -> P Text
string = go []
  where
    go acc t = case T.span (\c -> c /= '"' && c /= '\\') t of
      (a, b) -> case T.uncons b of
        Just ('"', r) -> Right (T.concat (reverse (a : acc)), r)
        Just ('\\', r) -> case T.uncons r of
          Just ('u', r1) -> do
            (n, r2) <- hex4 r1
            if n .&. 0xFC00 == 0xD800
              then case T.stripPrefix "\\u" r2 of
                Just r3 | Right (m, r4) <- hex4 r3, m .&. 0xFC00 == 0xDC00 ->
                  go (T.singleton (chr (0x10000 + ((n .&. 0x3FF) `shiftL` 10 .|. (m .&. 0x3FF)))) : a : acc) r4
                _ -> go ("\xFFFD" : a : acc) r2
              else go (T.singleton (if n .&. 0xFC00 == 0xDC00 then '\xFFFD' else chr n) : a : acc) r2
          Just (c, r1) | Just x <- lookup c [('n', '\n'), ('t', '\t'), ('r', '\r'), ('b', '\b'), ('f', '\f'), ('/', '/'), ('\\', '\\'), ('"', '"')] -> go (T.singleton x : a : acc) r1
          _ -> Left "a text in the JSON has an unknown escape"
        _ -> Left "a text in the JSON doesn't end"
    hex4 :: Text -> P Int
    hex4 r = let (h, r') = T.splitAt 4 r in
      if T.length h == 4 && T.all isHexDigit h then Right (T.foldl' (\a c -> a * 16 + digitToInt c) 0 h, r') else Left "a text in the JSON has a broken \\u"
