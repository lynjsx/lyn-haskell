-- | What every .lynh file has without an import, besides Haskell's Prelude.
module Lyn
  ( module Lyn.Server, module Lyn.Browser
  , Wire (..), Text, Generic, Int64, Map, Set, liftIO
  , when, unless, forM, forM_, void, isJust, isNothing, fromMaybe, mapMaybe, catMaybes
  , ToHtml (..), ToAttr (..), AttrValue (..), unsafeHtml, showNumber, tshow, readText
  ) where

import Control.Monad
import Control.Monad.IO.Class (liftIO)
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
