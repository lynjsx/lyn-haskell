# Cache

```haskell
-- ui/pages/index.lynh
figures :: Server Int
figures = Cache.remember "figures" 60 $ do
  Env.logValue ("working it out" :: Text)
  Env.now

index :: Component
index = do
  made <- figures
  return <p>{made}</p>
```

`Cache.remember key seconds work` takes the value from the cache, or does the work and keeps it. `Cache.set key value seconds`, `Cache.get key` (`Nothing` when it isn't there, too old, or of another type) and `Cache.delete key` do it by hand.

`CACHE_DRIVER` says where: `memory`, `file` (in `.lyn-cache/data`), or `redis` at `REDIS_HOST` and `REDIS_PORT` for several servers. The connection to Redis is neither encrypted nor signed in: use one on the same computer or network only.

What belongs to one account needs the account in its key.
