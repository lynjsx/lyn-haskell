module Lyn.Env (get, now, today, addDays, logValue) where
import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Json
import Lyn.Wire
-- | A value from the environment or .env, or the one given here
get :: MonadIO m => Text -> Text -> m Text
get k d = liftIO (askFor "env.get" [JText k, JText d])
-- | Seconds since 1970
now :: MonadIO m => m Int
now = liftIO (askFor "time.now" [])
-- | 2026-12-24
today :: MonadIO m => m Text
today = liftIO (askFor "time.today" [])
addDays :: MonadIO m => Text -> Int -> m Text
addDays d n = liftIO (askFor "time.add_days" [JText d, toWire n])
logValue :: (MonadIO m, Wire a) => a -> m ()
logValue v = void (liftIO (ask "log" [toWire v]))
