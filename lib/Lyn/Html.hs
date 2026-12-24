{-# LANGUAGE DataKinds, UndecidableInstances #-}
-- | Markup as a value. What the compiler writes for <b class="x">{n}</b> are calls of 'el', 'attr' and 'hole'.
module Lyn.Html
  ( Html (..), Attr (..), AttrValue (..), ToHtml (..), ToAttr (..), Dyn (..), Handler (..), Event (..), Server (..), Frame (..)
  , unsafeHtml, showNumber, escape, renderAttr, valueText, isVoid
  ) where

import Control.Monad.IO.Class (MonadIO (..))
import Data.Char (isAlpha, isAlphaNum)
import Data.IORef (IORef)
import Data.Int (Int64)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T
import GHC.TypeLits (ErrorMessage (..), TypeError)
import Lyn.Json

data Html
  = HNone
  | HText !Text
  | HRaw !Text
  | HMany [Html]
  | HEl !Int !Text [Attr] [Html]     -- ^ its number in the component, for the browser
  | HBlock !Int (Dyn Html)           -- ^ a part that the browser draws again when state changes
  | HRun !Text !Bool !Bool (Server Html) -- ^ a component: its name, whether somebody may not see it, whether it has state, and what it does
  | HOuter Html                      -- ^ what a component got between its tags: it belongs to the one that wrote it
  | HAct (Server Html)
  | HKey AttrValue Html              -- ^ a component in a list, with its key

-- | What runs on the server: pages, components, server functions. 'liftIO' does any 'IO' in it.
newtype Server a = Server { runServer :: Frame -> IO a }

-- | One component while it is drawn
data Frame = Frame
  { frameName :: !Text
  , frameState :: !(IORef [(Text, Json)])   -- the last one first
  , frameProps :: !(IORef [(Text, Json)])
  , frameLive :: !(IORef [(Text, Json)])
  , frameLives :: !(IORef Int)              -- how much of it changes in the browser
  }

instance Functor Server where fmap f (Server g) = Server (fmap f . g)
instance Applicative Server where
  pure a = Server (\_ -> pure a)
  Server f <*> Server a = Server (\e -> f e <*> a e)
instance Monad Server where Server a >>= k = Server (\e -> a e >>= \x -> runServer (k x) e)
instance MonadIO Server where liftIO a = Server (const a)
instance MonadFail Server where fail = liftIO . ioError . userError

instance Semigroup Html where
  HNone <> b = b
  a <> HNone = a
  HMany a <> HMany b = HMany (a ++ b)
  HMany a <> b = HMany (a ++ [b])
  a <> HMany b = HMany (a : b)
  a <> b = HMany [a, b]
instance Monoid Html where
  mempty = HNone
  mconcat = HMany
instance IsString Html where
  fromString = HText . T.pack

data Attr
  = Attr !Text AttrValue
  | Key AttrValue                    -- ^ which item of a list this is
  | Bound !Int !Text (Dyn AttrValue) -- ^ an attribute that follows state
  | On !Int !Text (Dyn (Event -> Handler ()))

data AttrValue = AText !Text | ABool !Bool | ANone

-- | A value that the browser works out too, and what the server gives it for that
data Dyn a = Dyn { dynProps :: [(Text, Json)], dynValue :: a }

-- | What runs in the browser when something happens there. On the server it is only a value.
newtype Handler a = Handler (IO a)
  deriving newtype (Functor, Applicative, Monad)

-- | What happened, as the browser tells it
data Event = Event

class ToHtml a where
  toHtml :: a -> Html
  listToHtml :: [a] -> Html
  listToHtml = HMany . map toHtml
instance ToHtml Html where toHtml = id
instance ToHtml Text where toHtml = HText
instance ToHtml Char where
  toHtml = HText . T.singleton
  listToHtml = HText . T.pack
instance ToHtml Int where toHtml = HText . T.pack . show
instance ToHtml Int64 where toHtml = HText . T.pack . show
instance ToHtml Integer where toHtml = HText . T.pack . show
instance ToHtml Double where toHtml = HText . showNumber
instance ToHtml () where toHtml _ = HNone
instance ToHtml a => ToHtml [a] where toHtml = listToHtml
instance TypeError ('Text "True and False aren't shown in markup. Write what is shown: if ... then ... else ...") => ToHtml Bool where toHtml _ = HNone
instance TypeError ('Text "State changes in the browser, when something happens there: in onClick={...}, onInput={...} or onMount={...}. This place only shows a value") => ToHtml (Handler a) where toHtml _ = HNone
instance TypeError ('Text "This is a function that still waits for a value, and markup shows values") => ToHtml (a -> b) where toHtml _ = HNone
instance TypeError ('Text "What the server does has no value yet: name <- ... on a line before the markup, and show name") => ToHtml (IO a) where toHtml _ = HNone
instance ToHtml a => ToHtml (Maybe a) where toHtml = maybe HNone toHtml

class ToAttr a where toAttr :: a -> AttrValue
instance ToAttr AttrValue where toAttr = id
instance ToAttr Text where toAttr = AText
instance ToAttr Bool where toAttr = ABool
instance ToAttr Int where toAttr = AText . T.pack . show
instance ToAttr Int64 where toAttr = AText . T.pack . show
instance ToAttr Integer where toAttr = AText . T.pack . show
instance ToAttr Double where toAttr = AText . showNumber
instance (a ~ Char) => ToAttr [a] where toAttr = AText . T.pack
instance ToAttr a => ToAttr (Maybe a) where toAttr = maybe ANone toAttr

-- | HTML that is markup already. Never with text from visitors
unsafeHtml :: Text -> Html
unsafeHtml = HRaw

-- | A number for people: 2, 12.5, 0.001 (show has 2.0 and 1.0e-3)
showNumber :: Double -> Text
showNumber d
  | isNaN d = "NaN"
  | isInfinite d = if d > 0 then "Infinity" else "-Infinity"
  | d == 0 = "0"
  | d < 0 = "-" <> showNumber (negate d)
  | otherwise =
      let (ds, e) = digits (show d)
          n = length ds
          s | e > 21 || e < -5 = take 1 ds ++ (if n > 1 then "." ++ drop 1 ds else "") ++ "e" ++ (if e > 0 then "+" else "-") ++ show (abs (e - 1))
            | e <= 0 = "0." ++ replicate (negate e) '0' ++ ds
            | n <= e = ds ++ replicate (e - n) '0'
            | otherwise = take e ds ++ "." ++ drop e ds
      in T.pack s
  where -- the digits that count, and where the point stands among them
    digits s = let (m, ex) = break (== 'e') s
                   (a, b) = break (== '.') m
                   raw = a ++ drop 1 b
                   lead = length (takeWhile (== '0') raw)
                   x = if null ex then 0 else read (drop 1 ex) :: Int
                   ds = reverse (dropWhile (== '0') (reverse (drop lead raw)))
               in (ds, length a - lead + x)

escape :: Text -> Text
escape t | T.any bad t = T.concatMap one t
         | otherwise = t
  where bad c = c == '&' || c == '<' || c == '>' || c == '"' || c == '\'' || c == '\0'
        one = \case { '&' -> "&amp;"; '<' -> "&lt;"; '>' -> "&gt;"; '"' -> "&quot;"; '\'' -> "&#39;"; '\0' -> "\xFFFD"; c -> T.singleton c }

isVoid :: Text -> Bool
isVoid t = t `elem` ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "param", "source", "track", "wbr"]

-- | As runtime/dist/lyn.js (applyAttr) does it in the browser: change both
renderAttr :: Text -> AttrValue -> Text
renderAttr name v
  | lower `elem` ["disabled", "checked", "selected", "readonly", "required", "multiple", "hidden", "open", "autofocus", "novalidate"] =
      if true then " " <> name else ""
  | "on" `T.isPrefixOf` lower || lower == "srcdoc" = "" -- never from data
  | ABool b <- v, lower `elem` ["draggable", "spellcheck", "contenteditable"] || "aria-" `T.isPrefixOf` lower = " " <> name <> "=\"" <> (if b then "true" else "false") <> "\""
  | otherwise = case v of
      ANone -> ""
      ABool False -> ""
      ABool True | lower == "value" -> put "1"
                 | otherwise -> put ""
      AText "" | lower == "class" -> ""
      AText t | lower `elem` ["href", "xlink:href", "src", "action", "formaction", "poster", "cite", "srcset", "data", "ping"] -> put (safeUrl lower t)
              | otherwise -> put t
  where
    lower = T.toLower name
    put t = " " <> name <> "=\"" <> escape t <> "\""
    true = case v of { ABool b -> b; AText t -> t /= "" && t /= "0"; ANone -> False }

-- | What value={...} shows
valueText :: AttrValue -> Text
valueText = \case { AText t -> t; ABool True -> "1"; _ -> "" }

safeUrl :: Text -> Text -> Text
safeUrl name url
  | name == "srcset" = if all (\c -> let u = T.takeWhile (not . space) (T.dropWhile space c) in safeUrl "src" u == u) (T.splitOn "," url) then url else "about:blank"
  | otherwise = case T.uncons bare of
      Just (c, _) | c < '\x80', isAlpha c, (scheme, rest) <- T.span (\x -> x < '\x80' && isAlphaNum x || x `elem` ("+.-" :: String)) bare, ":" `T.isPrefixOf` rest ->
        let s = T.toLower scheme in
        if s `elem` ["http", "https", "mailto", "tel", "sms", "blob"] || (s == "data" && name `elem` ["src", "poster", "srcset"] && "data:image/" `T.isPrefixOf` T.toLower bare)
          then url else "about:blank"
      _ -> url
  where bare = T.filter (`notElem` ("\t\n\r" :: String)) (T.dropWhile (<= ' ') url)
        space c = c `elem` (" \t\n\f\r" :: String)
