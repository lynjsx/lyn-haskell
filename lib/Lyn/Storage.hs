-- | Files of the app: texts, and what visitors upload.
module Lyn.Storage (put, putUpload, get, delete, url) where
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Http (Upload)
import Lyn.Json
import Lyn.Wire
put :: MonadIO m => Text -> Text -> m Bool
put name t = liftIO (askFor "storage.put" [JText name, JText t])
putUpload :: MonadIO m => Text -> Upload -> m Bool
putUpload name u = liftIO (askFor "storage.put_upload" [JText name, toWire u])
get :: MonadIO m => Text -> m (Maybe Text)
get name = liftIO (askFor "storage.get" [JText name])
delete :: MonadIO m => Text -> m Bool
delete name = liftIO (askFor "storage.del" [JText name])
-- | An address for so many seconds
url :: MonadIO m => Text -> Int -> m Text
url name s = liftIO (askFor "storage.url" [JText name, toWire s])
