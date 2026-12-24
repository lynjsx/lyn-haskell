-- | The request and the answer.
module Lyn.Http (Request (..), request, param, query, header, body, cookie, setHeader, setStatus, redirect, redirectAway, respond, respondJson, respondCsv, files, Upload (..)) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import GHC.Generics (Generic)
import Lyn.Host
import Lyn.Json
import Lyn.Wire

data Request = Request { method, path, ip :: Text } deriving (Show, Eq, Generic, Wire)
data Upload = Upload { field, filename, mime :: Text, size :: Int } deriving (Show, Eq, Generic, Wire)

request :: MonadIO m => m Request
request = liftIO $ do
  j <- ask "http.req" []
  let t k = case Lyn.Json.field k j of { Just (JText x) -> x; _ -> "" }
  pure (Request (t "method") (t "path") (t "ip"))
-- | A part of the address, @{id}@ in the route
param :: MonadIO m => Text -> m Text
param k = liftIO (askFor "http.param" [JText k])
-- | What stands after ? in the address; "" when it isn't there
query :: MonadIO m => Text -> m Text
query k = liftIO (askFor "http.query" [JText k])
header :: MonadIO m => Text -> m Text
header k = liftIO (askFor "http.header" [JText k])
-- | The JSON or the form that came
body :: (MonadIO m, Wire a) => m a
body = liftIO $ ask "http.body" [] >>= \j -> case fromWire j of { Right a -> pure a; Left e -> void (ask "throw" [toWire (422 :: Int), JText e]) >> ioError (userError "body") }
cookie :: MonadIO m => Text -> m Text
cookie k = liftIO (askFor "http.cookie" [JText k])
setHeader :: MonadIO m => Text -> Text -> m ()
setHeader k v = void (liftIO (ask "http.set_header" [JText k, JText v]))
setStatus :: MonadIO m => Int -> m ()
setStatus n = void (liftIO (ask "http.status" [toWire n]))
-- | To a page of this site; nothing after it runs
redirect, redirectAway :: MonadIO m => Text -> m a
redirect u = liftIO (ask "http.redirect" [JText u] >> ioError (userError "redirect"))
-- | To another site
redirectAway u = liftIO (ask "http.redirect_away" [JText u] >> ioError (userError "redirect"))
-- | Status, type and text: @Http.respond 200 "text/calendar" text@
respond :: MonadIO m => Int -> Text -> Text -> m a
respond n kind t = liftIO (ask "http.respond" [toWire n, JText kind, JText t] >> ioError (userError "respond"))
respondJson :: (MonadIO m, Wire b) => Int -> b -> m a
respondJson n v = respond n "application/json" (wireText v)
-- | A file for a spreadsheet; the first line has the names of the fields
respondCsv :: (MonadIO m, Wire b) => Text -> [b] -> m a
respondCsv name rows = liftIO (ask "http.csv" [JText name, toWire rows] >> ioError (userError "csv"))
files :: MonadIO m => m [Upload]
files = liftIO $ ask "http.files" [] >>= \case
  JList l -> pure [ Upload (t "field" j) (t "filename" j) (t "mime" j) (maybe 0 (either (const 0) id . fromWire) (Lyn.Json.field "size" j)) | j <- l ]
  _ -> pure []
  where t k j = case Lyn.Json.field k j of { Just (JText x) -> x; _ -> "" }
