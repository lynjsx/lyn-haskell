# Server functions and addresses

## Functions for the page: @Rpc

```haskell
-- ui/pages/index.lynh
data Item = Item { id :: Int, name :: Text, count :: Int } deriving (Show, Eq)

-- @Rpc
-- @Public
-- @RateLimit 20 60
addItem :: Text -> Int -> Server Item
addItem name count = do
  when (T.null (T.strip name) || T.length name > 100) $ fail' 422 "The name has 1 to 100 characters."
  when (count < 1) $ fail' 422 "At least one, please."
  new <- Db.insert "INSERT INTO items (name, count) VALUES (?, ?)" [Db.p (T.strip name), Db.p count]
  pure Item { id = new, name = T.strip name, count }

index :: Component
index = do
  there <- Db.query "SELECT id, name, count FROM items ORDER BY id" [] :: Server [Item]
  items <- state there
  name <- state ""
  return
    <main>
      <ul>{[ <li key={i.id}>{i.count} x {i.name}</li> | i <- items ]}</ul>
      <form onSubmit={do { new <- addItem name 1; items =: items ++ [new]; name =: "" }}>
        <input name="name" value={name} onInput={\e -> name =: targetValue e} />
        <button>Add</button>
      </form>
    </main>
```

```sql
-- database/migrations/001_items.sql
CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT NOT NULL, count INTEGER NOT NULL);
-- down
DROP TABLE items;
```

- A handler calls the function like one of its own, and waits for the answer.
- One of these lines must stand above it, or it isn't compiled: `-- @Public` for everybody, `-- @Auth` for those who are signed in, `-- @Auth "staff"` for a role, `-- @Permission "items.add"` for a permission.
- `-- @RateLimit 20 60`: 20 calls in 60 seconds from one address, then 429.
- What the browser sends must have the types of the function: a text for an `Int`, a fraction, a missing or an extra argument is a 422 before your code runs.
- `invalid [("email", "This isn't an address"), ("name", "Say who you are")]` ends the function with 422 and says what is wrong with each field.
- `fail' 422 "text"` ends the function, and `require ok 403 "text"` does so unless `ok`. The text of a status below 500 is for the visitor; that of 500 and above goes to the log only, as does an exception or an `error`.
- All functions with `-- @Rpc` can be called by anybody who knows how to write a request, so checks belong into the function, not into the page.

## Addresses for others: @Route

```haskell
-- ui/api.lynh
import Ui.Pages.Index (Item (..))

newtype New = New { name :: Text }
data Made = Made { id :: Int }

-- @Route GET "/api/items/{id}"
oneItem :: Server Item
oneItem = do
  key <- Http.param "id"
  found <- Db.one "SELECT id, name, count FROM items WHERE id = ?" [Db.p key]
  maybe (fail' 404 "There is no such item") pure found

-- @Route POST "/api/items"
-- @Auth
postItem :: Server Made
postItem = do
  new <- Http.body :: Server New
  made <- Db.insert "INSERT INTO items (name, count) VALUES (?, 1)" [Db.p new.name]
  Http.setStatus 201
  pure (Made made)

-- @Route GET "/items.csv"
itemsCsv :: Server ()
itemsCsv = do
  rows <- Db.query "SELECT id, name, count FROM items" [] :: Server [Item]
  Http.respondCsv "items.csv" rows

-- @Route GET "/feed.xml"
feed :: Server ()
feed = Http.respond 200 "application/xml" "<rss version=\"2.0\"></rss>"
```

What the function gives is sent as JSON. **A route without a guard is open to all**; `lynh list` shows who may use what. A `GET` must not change anything.

| | |
|---|---|
| `Http.param "id"`, `Http.query "q"` | from the address |
| `Http.body` | the form or the JSON, as the type that you ask for; 422 if it doesn't fit |
| `Http.files` | [uploads](uploads-and-storage.md) |
| `Http.header "X-Name"`, `Http.cookie "name"` | from the headers; "" if it isn't there |
| `Http.request` | its `method`, `path` and `ip` |
| `Http.setStatus 201`, `Http.setHeader "X-Name" "value"` | for the answer |
| `Http.redirect "/"`, `Http.respond status type text`, `Http.respondJson status value`, `Http.respondCsv name rows` | end the request |

Requests of other sites' pages are refused for everything but `GET`: a program that isn't a browser can call `/api/items`, a page of another site can't. There are no settings to open an address for other sites (CORS).
