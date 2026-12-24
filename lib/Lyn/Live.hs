-- | Values that go to every open page.
module Lyn.Live (publish, allow) where
import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Json
import Lyn.Wire
publish :: (MonadIO m, Wire a) => Text -> a -> m ()
publish channel v = void (liftIO (ask "live.publish" [JText channel, toWire v]))
-- | In a function with @-- \@Init@: who may listen to a channel, "public", "auth" or a permission
allow :: MonadIO m => Text -> Text -> m ()
allow channel who = void (liftIO (ask "live.allow" [JText channel, JText who]))
