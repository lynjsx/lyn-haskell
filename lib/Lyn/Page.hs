-- | What stands in the head of the page.
module Lyn.Page (title, description, stylesheet, adminGroup) where
import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Json
import Lyn.Wire
title :: MonadIO m => Text -> m ()
title t = void (liftIO (ask "page.title" [JText t]))
description :: MonadIO m => Text -> m ()
description t = void (liftIO (ask "page.meta" [JText "description", JText t]))
stylesheet :: MonadIO m => Text -> m ()
stylesheet u = void (liftIO (ask "page.stylesheet" [JText u]))
-- | In a function with @-- \@Init@: a group in the menu of the admin (name, title, order, icon)
adminGroup :: MonadIO m => Text -> Text -> Int -> Text -> m ()
adminGroup n t o i = void (liftIO (ask "admin.group" [JText n, JText t, toWire o, JText i]))
