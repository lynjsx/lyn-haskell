module Lyn.Mail (send) where
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Json
-- | To, subject and HTML. In development the mail is shown in Studio
send :: MonadIO m => Text -> Text -> Text -> m Bool
send to subject html = liftIO (askFor "mail.send" [JText to, JText subject, JText html])
