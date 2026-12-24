-- | Values kept for some seconds.
module Lyn.Cache (get, set, delete, remember) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Json
import Lyn.Wire

get :: (MonadIO m, Wire a) => Text -> m (Maybe a)
get k = liftIO $ ask "cache.get" [JText k] >>= \case { JNull -> pure Nothing; j -> pure (either (const Nothing) Just (fromWire j)) }
set :: (MonadIO m, Wire a) => Text -> a -> Int -> m ()
set k v s = void (liftIO (ask "cache.set" [JText k, toWire v, toWire s]))
delete :: MonadIO m => Text -> m ()
delete k = void (liftIO (ask "cache.del" [JText k]))
-- | The value under this key, or what the action gives, kept for so many seconds
remember :: (MonadIO m, Wire a) => Text -> Int -> m a -> m a
remember k s act = get k >>= \case { Just v -> pure v; Nothing -> do { v <- act; set k v s; pure v } }
