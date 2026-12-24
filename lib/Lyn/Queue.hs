-- | Work for later: @Queue.push "send_mail" userId@ runs the function with @-- \@Job "send_mail"@.
module Lyn.Queue (push, pushOnce, pushFor, pushIn, progress, Status (..), get) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Lyn.Host
import Lyn.Json
import Lyn.Wire

push :: (MonadIO m, Wire a) => Text -> a -> m Int
push job v = liftIO (askFor "queue.push" [JText job, toWire v])
-- | Not again while one with this key waits
pushOnce :: (MonadIO m, Wire a) => Text -> Text -> a -> m Int
pushOnce key job v = liftIO (askFor "queue.push" [JText job, toWire v, JText key])
-- | For an account: @Queue.pushFor me.id "export" project@. Queue.get tells only this one, and an admin, about it
pushFor :: (MonadIO m, Wire a) => Int -> Text -> a -> m Int
pushFor owner job v = liftIO (askFor "queue.push" [JText job, toWire v, JText "", JText (T.pack (show owner))])
-- | Not before so many seconds
pushIn :: (MonadIO m, Wire a) => Int -> Text -> a -> m Int
pushIn seconds job v = liftIO (askFor "queue.push" [JText job, toWire v, JText "", JText "", toWire seconds])
-- | In a job: how far it is, 0 to 100, and a word about it
progress :: MonadIO m => Int -> Text -> m ()
progress n t = void (liftIO (ask "queue.progress" [toWire n, JText t]))
data Status = Status { status :: Text, percent :: Int, note, error :: Text } deriving (Show, Eq, Generic, Wire)
get :: MonadIO m => Int -> m (Maybe Status)
get i = liftIO $ ask "queue.get" [toWire i] >>= \case
  j@(JObject _) -> let t k = case field k j of { Just (JText x) -> x; _ -> "" }
                   in pure (Just (Status (t "status") (maybe 0 (either (const 0) id . fromWire) (field "progress" j)) (t "message") (t "error")))
  _ -> pure Nothing
