-- | What every .lynh file has without an import, besides Haskell's Prelude.
module Lyn
  ( module Lyn.Server, module Lyn.Browser
  , Wire (toWire, fromWire), Text, Generic, Int64, Map, Set, liftIO
  , when, unless, forM, forM_, filterM, void, isJust, isNothing, fromMaybe, mapMaybe, catMaybes, listToMaybe, maybeToList
  , ToHtml (..), ToAttr (..), AttrValue (..), unsafeHtml, showNumber, tshow, readText, thousands, formatMoney, classes, urlEncode
  ) where

import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Data.Char (intToDigit, isAlphaNum, isAscii, ord, toUpper)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Maybe
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lyn.Browser
import Lyn.Html
import Lyn.Server (Component, Event, Handler, Html, Server, State, call, context, fail', invalid, live, liveFrom, require, state, (%=), (+=), (-=), (<~), (=:))
import Lyn.Wire
import Text.Read (readMaybe)

-- | show, as Text
tshow :: Show a => a -> Text
tshow = T.pack . show

-- | A text from a field as a value: @readText quantity :: Maybe Int@
readText :: Read a => Text -> Maybe a
readText = readMaybe . T.unpack

-- | 1234567 is "1,234,567"
thousands :: Int -> Text
thousands n = (if n < 0 then "-" else "") <> T.intercalate "," (groups (T.pack (dropWhile (== '-') (show n))))
  where groups t | T.length t <= 3 = [t]
                 | otherwise = groups (T.dropEnd 3 t) ++ [T.takeEnd 3 t]

-- | Cents as an amount: 123456 is "1,234.56"
formatMoney :: Int -> Text
formatMoney c = (if c < 0 then "-" else "") <> thousands (abs (c `quot` 100)) <> "." <> T.justifyRight 2 '0' (tshow (abs (c `rem` 100)))

-- | The names that count, for class: @classes ["card", if done then "done" else ""]@
classes :: [Text] -> Text
classes = T.unwords . filter (not . T.null)

-- | A text as a part of an address
urlEncode :: Text -> Text
urlEncode = T.concatMap one
  where
    one c | isAscii c && (isAlphaNum c || c `elem` ("-_.~" :: String)) = T.singleton c
          | otherwise = T.concat (map hex (bytes (ord c)))
    hex b = T.pack ['%', upper (b `div` 16), upper (b `mod` 16)]
    upper = toUpper . intToDigit
    bytes n | n < 0x80 = [n]
            | n < 0x800 = [0xC0 + n `div` 64, 0x80 + n `mod` 64]
            | n < 0x10000 = [0xE0 + n `div` 4096, 0x80 + n `div` 64 `mod` 64, 0x80 + n `mod` 64]
            | otherwise = [0xF0 + n `div` 262144, 0x80 + n `div` 4096 `mod` 64, 0x80 + n `div` 64 `mod` 64, 0x80 + n `mod` 64]
