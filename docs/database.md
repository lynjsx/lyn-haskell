# Database

SQLite, in the file that `lyn.json` names: `"database": "database/app.sqlite"`. Without it the app has a database in memory, which is empty after each start.

```sql
-- database/migrations/001_accounts.sql
CREATE TABLE accounts (id INTEGER PRIMARY KEY, name TEXT NOT NULL, cents INTEGER NOT NULL CHECK (cents >= 0));
INSERT INTO accounts (name, cents) VALUES ('Ada', 5000), ('Grace', 100);
-- down
DROP TABLE accounts;
```

`lynh migrate` runs the files in `database/migrations/` that haven't run yet, in the order of their names. `lynh migrate --rollback` undoes those of the last time with the part under `-- down`. `dev` and `serve` don't migrate by themselves.

```haskell
-- ui/pages/index.lynh
data Account = Account { id :: Int, name :: Text, cents :: Int } deriving (Show, Eq)

everybody :: Server [Account]
everybody = Db.query "SELECT id, name, cents FROM accounts ORDER BY id" []

-- @Rpc
-- @Public
send :: Int -> Int -> Int -> Server [Account]
send from to cents = do
  when (cents <= 0) $ fail' 422 "An amount above zero, please."
  Db.transaction $ do
    taken <- Db.exec "UPDATE accounts SET cents = cents - ? WHERE id = ? AND cents >= ?" [Db.p cents, Db.p from, Db.p cents]
    given <- Db.exec "UPDATE accounts SET cents = cents + ? WHERE id = ?" [Db.p cents, Db.p to]
    when (taken /= 1 || given /= 1) $ fail' 422 "That didn't work."
  everybody

index :: Component
index = do
  first <- everybody
  accounts <- state first
  return
    <main>
      <ul>{[ <li key={a.id}>{a.name}: {formatMoney a.cents}</li> | a <- accounts ]}</ul>
      <button onClick={accounts =: send 1 2 1000}>10.00 from Ada to Grace</button>
    </main>
```

| | |
|---|---|
| `Db.query sql values` | all rows |
| `Db.one sql values` | the first row, or `Nothing` |
| `Db.value sql values` | the first column of the first row: `n <- Db.value "SELECT COUNT(*) FROM items" [] :: Server Int` |
| `Db.exec sql values` | how many rows were changed |
| `Db.insert sql values` | the id of the new row |
| `Db.tryExec sql values` | the same as `Db.exec`, but `Left text` when SQLite refuses it, such as a name that is there already |
| `Db.transaction work` | all or nothing: when the work ends with an error, nothing stays. One in another one is a part of it |

A row becomes a record: a field has the name of its column, and `itemName` also takes `item_name`. A `Maybe` takes NULL. Say which type you want, with a signature or `:: Server [Item]`. `Db.Row` is a row without a record.

The values are a list with one `Db.p value` for each `?`. **Never put a value into the text of the statement**, not even one that you have checked. A wrong number of values, or a second statement behind a `;`, is an error.

A mistake in SQL ends the request with a 500; the log has SQLite's words.
