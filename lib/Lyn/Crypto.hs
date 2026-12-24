module Lyn.Crypto (sha256, hmac, randomHex, same) where
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Json
import Lyn.Wire
sha256 :: MonadIO m => Text -> m Text
sha256 t = liftIO (askFor "crypto.sha256" [JText t])
-- | HMAC-SHA256 of the text with this key
hmac :: MonadIO m => Text -> Text -> m Text
hmac key t = liftIO (askFor "crypto.hmac" [JText key, JText t])
randomHex :: MonadIO m => Int -> m Text
randomHex n = liftIO (askFor "crypto.random" [toWire n])
-- | Compares without telling by its time where they differ
same :: MonadIO m => Text -> Text -> m Bool
same a b = liftIO (askFor "crypto.same" [JText a, JText b])
