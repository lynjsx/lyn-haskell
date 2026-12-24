# Signing in and permissions

Lyn has sessions, hashes for passwords, roles and permissions. The table of accounts and the page to sign in are yours. `lynh new my-app --template=saas` starts with both.

```json
{ "name": "my-app", "database": "database/app.sqlite", "auth": { "table": "users" } }
```

With `"auth"` in `lyn.json` the account is read from its table again with each request: a role that was taken away is gone at once, a new password or a deleted account ends the sessions. The table needs a column `id`; `role` is used by the guards, `password_hash` never leaves the server with the account.

```sql
-- database/migrations/001_users.sql
CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT NOT NULL UNIQUE, name TEXT NOT NULL, role TEXT NOT NULL DEFAULT 'member', password_hash TEXT NOT NULL);
CREATE TABLE posts (id INTEGER PRIMARY KEY, user_id INTEGER NOT NULL, title TEXT NOT NULL);
-- down
DROP TABLE posts;
DROP TABLE users;
```

```haskell
-- app/accounts.lynh
data Account = Account { id :: Int, email, name, role, passwordHash :: Text }

-- @Rpc
-- @Public
-- @RateLimit 10 60
signIn :: Text -> Text -> Server ()
signIn email password = do
  found <- Db.one "SELECT * FROM users WHERE email = ?" [Db.p (T.toLower (T.strip email))] :: Server (Maybe Account)
  good <- case found of
    Just a -> Auth.verifyPassword password a.passwordHash
    Nothing -> False <$ Auth.hashPassword password -- as slow, so that nobody finds out who has an account
  case found of
    Just a | good -> Auth.login Auth.User { id = a.id, email = a.email, name = a.name, role = a.role }
    _ -> fail' 422 "Wrong address or password."

-- @Rpc
-- @Auth
signOut :: Server ()
signOut = Auth.logout

-- @Rpc
-- @Auth
deletePost :: Int -> Server Bool
deletePost post = do
  -- whose post is it?
  me <- Auth.user
  gone <- Db.exec "DELETE FROM posts WHERE id = ? AND user_id = ?" [Db.p post, Db.p ((.id) <$> me)]
  pure (gone == 1)

-- @Rpc
-- @Permission "posts.delete" label="Delete posts of others" group="Posts"
deleteAny :: Int -> Server Bool
deleteAny post = (== 1) <$> Db.exec "DELETE FROM posts WHERE id = ?" [Db.p post]

-- @Init
start :: Server ()
start = do
  Auth.grant "editor" ["posts.*"]
  Auth.grant "admin" ["*"]
```

```haskell
-- ui/pages/login.lynh
import App.Accounts

login :: Component
login = do
  email <- state ""
  password <- state ""
  return
    <form onSubmit={do { signIn email password; navigate "/account"; reload }}>
      <input type="email" name="email" value={email} onInput={\e -> email =: targetValue e} />
      <input type="password" name="password" value={password} onInput={\e -> password =: targetValue e} />
      <button>Sign in</button>
    </form>

-- @Page "/account"
-- @Auth
account :: Component
account = do
  me <- Auth.user
  may <- Auth.isAllowed "posts.delete"
  return
    <main>
      <h1>{(.name) <$> me}</h1>
      {if may then <p>You may delete any post.</p> else mempty}
      <button onClick={do { signOut; navigate "/login"; reload }}>Sign out</button>
    </main>
```

- `Auth.hashPassword "..."` makes the hash (PBKDF2, 600,000 rounds).
- A visitor who isn't signed in is sent from a guarded page to `/login`, if the app has that page. Otherwise the answer is 401.
- `Auth.user` is `Nothing` for a guest.

## Guards

| | on |
|---|---|
| `-- @Auth` | pages, `@Rpc`, `@Route` |
| `-- @Auth "admin" "staff"` | the same: one of these roles, spelled exactly like this. An admin isn't staff by himself |
| `-- @Permission "posts.delete"` | the same. `label` and `group` are for Lyn Admin |
| `-- @RateLimit 10 60` | the same: 10 in 60 seconds for one address |

Several lines must all be fulfilled. An annotation with a spelling mistake is an error, and so is one that doesn't fit what stands below it.

In the code: `Auth.isAllowed "posts.delete"` answers, `Auth.requirePermission "posts.delete"` ends the request with 401 or 403. Hiding a button with `if may` protects nothing: the function that it calls needs its own guard. The attribute `permission="..."` that other ports have isn't there.

`Auth.grant` gives a role its permissions, in a function with `-- @Init`, which runs when the app starts. A line that you take out of the code is gone with the next start. [Lyn Admin](admin.md) can give more: roles and groups that are kept in the database.

There is no other middleware: what several functions have to check, they call.

## The session

```haskell
-- app/visits.lynh
-- @Rpc
-- @Public
visit :: Server Int
visit = do
  before <- Auth.sessionGet "visits"
  let n = fromMaybe 0 before + 1
  Auth.sessionSet "visits" n
  pure n
```

This works without an account too. A session ends after 12 hours without a visit, and after 7 days in any case. The cookie holds a random number only, is `HttpOnly` and `SameSite=Lax`, and behind HTTPS `Secure`. `Auth.endSessions userId` ends all sessions of an account.

`Auth.signToken` and `Auth.verifyToken` make and read signed texts (JWT, HS256, with the key `APP_KEY`). Signing in with other services (OAuth) isn't there: see [limits](limits.md).
