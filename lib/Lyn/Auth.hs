-- | Who is signed in, and what they may do.
module Lyn.Auth (User (..), user, login, logout, endSessions, isAllowed, requirePermission, grant, hashPassword, verifyPassword, isDev, sessionGet, sessionSet, sessionDelete, signToken, verifyToken) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Text (Text)
import GHC.Generics (Generic)
import Lyn.Host
import Lyn.Json
import Lyn.Wire

-- | The app's users have these four; a user of your own type works with 'login' and 'user' too, when it has an id
data User = User { id :: Int, email, name, role :: Text } deriving (Show, Eq, Generic, Wire)

-- | Nothing when nobody is signed in
user :: MonadIO m => m (Maybe User)
user = liftIO $ ask "auth.user" [] >>= \case
  j@(JObject _) -> pure (Just (User (int j) (str "email" j) (str "name" j) (str "role" j)))
  _ -> pure Nothing
  where str k j = case field k j of { Just (JText t) -> t; _ -> "" }
        int j = maybe 0 (either (const 0) Prelude.id . fromWire) (field "id" j)
login :: (MonadIO m, Wire u) => u -> m ()
login u = void (liftIO (ask "auth.login" [toWire u]))
logout :: MonadIO m => m ()
logout = void (liftIO (ask "auth.logout" []))
-- | Signs this user out everywhere, after a new password
endSessions :: MonadIO m => Int -> m ()
endSessions i = void (liftIO (ask "auth.end_sessions" [JText (wireText i)]))
isAllowed :: MonadIO m => Text -> m Bool
isAllowed k = liftIO (askFor "auth.is_allowed" [JText k])
requirePermission :: MonadIO m => Text -> m ()
requirePermission k = void (liftIO (ask "auth.require_perm" [JText k]))
-- | In a function with @-- \@Init@: what a role may do
grant :: MonadIO m => Text -> [Text] -> m ()
grant role ks = void (liftIO (ask "auth.grant" [JText role, JList (map JText ks)]))
hashPassword :: MonadIO m => Text -> m Text
hashPassword t = liftIO (askFor "auth.hash" [JText t])
verifyPassword :: MonadIO m => Text -> Text -> m Bool
verifyPassword t h = liftIO (askFor "auth.verify" [JText t, JText h])
isDev :: MonadIO m => m Bool
isDev = liftIO (askFor "auth.is_dev" [])
sessionGet :: (MonadIO m, Wire a) => Text -> m (Maybe a)
sessionGet k = liftIO $ either (const Nothing) Just . fromWire <$> ask "session.get" [JText k] >>= \m -> pure m
sessionSet :: (MonadIO m, Wire a) => Text -> a -> m ()
sessionSet k v = void (liftIO (ask "session.set" [JText k, toWire v]))
sessionDelete :: MonadIO m => Text -> m ()
sessionDelete k = void (liftIO (ask "session.del" [JText k]))
-- | A token with these values, for so many seconds
signToken :: (MonadIO m, Wire a) => a -> Int -> m Text
signToken v s = liftIO (askFor "jwt.sign" [toWire v, toWire s])
verifyToken :: (MonadIO m, Wire a) => Text -> m (Maybe a)
verifyToken t = liftIO $ either (const Nothing) Just . fromWire <$> ask "jwt.verify" [JText t]
