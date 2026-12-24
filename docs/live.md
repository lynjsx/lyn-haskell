# Live values

A value that follows what happens on the server, for all who have the page open:

```haskell
-- ui/pages/index.lynh
-- @Rpc
-- @Public
votes :: Server Int
votes = Db.value "SELECT n FROM votes" []

-- @Rpc
-- @Public
-- @RateLimit 30 60
vote :: Server ()
vote = do
  _ <- Db.exec "UPDATE votes SET n = n + 1" []
  Live.publish "votes" ()

-- @Init
start :: Server ()
start = Live.allow "votes" "public"

index :: Component
index = do
  n <- liveFrom "votes" votes
  return <button onClick={vote}>{n} votes</button>
```

```sql
-- database/migrations/001_votes.sql
CREATE TABLE votes (n INTEGER NOT NULL);
INSERT INTO votes VALUES (0);
-- down
DROP TABLE votes;
```

- `liveFrom channel function`: when something is published on the channel, the browser calls the server function again and shows what it gives. The function decides what this visitor may see.
- `live channel first` takes the published value itself: `Live.publish "votes" (5 :: Int)` sets it for all.
- `Live.publish channel value` tells all who listen.
- `Live.allow` says who may listen: `"public"`, `"auth"`, `"role:staff"`, a permission, or `"owner"` for `"user:*"` and `"job:*"`. Without it nobody may.

The browser keeps a connection open for it (server-sent events), at most 128 of them at a time. Channels are inside one server process: with several, each knows its own visitors only. A component that the browser itself draws, in a part that follows state, can't have live values.
