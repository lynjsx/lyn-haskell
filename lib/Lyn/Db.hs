-- | SQLite. The values stand apart from the SQL, for each ? one: @Db.query "select * from items where id = ?" [Db.p itemId]@.
-- A row becomes a record whose fields have the names of the columns (item_name or itemName).
module Lyn.Db (query, one, value, exec, insert, tryExec, transaction, p, Param, Row, Json) where

import Control.Exception (mask, onException)
import Control.Monad.IO.Class
import Data.Text (Text)
import Lyn.Host
import Lyn.Html (Server (..))
import Lyn.Json
import Lyn.Wire

type Param = Json
-- | A row without a record of its own: the columns by name
type Row = [(Text, Json)]

-- | A value for a ? in the SQL
p :: Wire a => a -> Param
p = toWire

query :: (MonadIO m, Wire a) => Text -> [Param] -> m [a]
query sql ps = liftIO (askFor "db.query" [JText sql, JList ps])
-- | The first row, if there is one
one :: (MonadIO m, Wire a) => Text -> [Param] -> m (Maybe a)
one sql ps = liftIO $ ask "db.one" [JText sql, JList ps] >>= \case
  JNull -> pure Nothing
  j -> either (\e -> ioError (userError ("db.one: " ++ show e))) (pure . Just) (fromWire j)
-- | The first column of the first row: @n <- Db.value "select count(*) from items" [] :: Server Int@
value :: (MonadIO m, Wire a) => Text -> [Param] -> m a
value sql ps = liftIO $ ask "db.one" [JText sql, JList ps] >>= \case
  JObject ((_, v) : _) -> either (\e -> ioError (userError ("db.value: " ++ show e))) pure (fromWire v)
  _ -> ioError (userError "db.value: there is no row")
-- | How many rows changed
exec :: MonadIO m => Text -> [Param] -> m Int
exec sql ps = liftIO (askFor "db.exec" [JText sql, JList ps])
-- | The id of the new row
insert :: MonadIO m => Text -> [Param] -> m Int
insert sql ps = liftIO (askFor "db.insert" [JText sql, JList ps])
-- | For what the database may refuse (a name that is taken): Left has its reason
tryExec :: MonadIO m => Text -> [Param] -> m (Either Text Int)
tryExec sql ps = liftIO $ ask "db.try" [JText sql, JList ps] >>= \case
  j | Just (JText e) <- field "error" j -> pure (Left e)
    | Just (JInt n) <- field "n" j -> pure (Right (fromInteger n))
  _ -> pure (Right 0)
-- | All of it or nothing
transaction :: Server a -> Server a
transaction (Server act) = Server $ \f -> mask $ \restore -> do
  _ <- ask "db.begin" []
  r <- restore (act f) `onException` ask "db.rollback" []
  _ <- ask "db.commit" []
  pure r
