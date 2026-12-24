# Lyn Admin

`/_lyn/admin` is for those who run the app, in production too: lists and forms made from your functions, exports of tables, roles and groups.

```haskell
-- app/orders.lynh
data Order = Order { id :: Int, name :: Text, paid :: Bool }

-- @Admin title="Orders" type="table" group="Shop"
-- @Permission "orders.see"
orders :: Server [Order]
orders = Db.query "SELECT id, name, paid FROM orders ORDER BY id" []

-- @Admin title="Mark as paid" type="form" group="Shop" confirm="Is it paid?"
-- @Permission "orders.pay"
markPaid :: Int -> Server Text
markPaid order = do
  n <- Db.exec "UPDATE orders SET paid = 1 WHERE id = ?" [Db.p order]
  pure (if n == 1 then "Done" else "There is no such order")

-- @Init
start :: Server ()
start = do
  Auth.grant "staff" ["admin.access", "orders.*"]
  Page.adminGroup "Shop" "cart" 1 "Orders and what belongs to them"
```

```sql
-- database/migrations/001_orders.sql
CREATE TABLE orders (id INTEGER PRIMARY KEY, name TEXT NOT NULL, paid INTEGER NOT NULL DEFAULT 0);
INSERT INTO orders (name) VALUES ('Mug');
-- down
DROP TABLE orders;
```

`type` is `table`, `stats`, `chart`, `log`, `detail`, `form`, `import`, `action` or `custom`; without it a function with `-- @Admin` is a table. A function with parameters gets a field for each, and `fields='{"role": {"options": ["member", "admin"]}}'` says more about them. `confirm` asks first, `danger=true` makes the button red. A function with `-- @Admin` and without `-- @Rpc` or `-- @Route` can be called by the console only.

The console has its own guide with every setting and an example for each type: **Docs** at the top.

Functions with an address below `/api/admin`, in a module with `Admin` in its name, with a name such as `adminUsers`, or with `-- @Auth "admin"` are there without `-- @Admin`, and Lyn takes the type that fits the name. `"admin": {"autoDiscover": false}` in `lyn.json` ends that, and `-- @Admin hidden=true` hides one.

## Who gets in

- an account with the role `admin`, `super`, `superadmin`, `super_admin` or `owner`, or with the permission `admin.access`
- who knows `LYN_ADMIN_PASSWORD`, or the password whose hash is in `LYN_ADMIN_PASSWORD_HASH` (made by `Auth.hashPassword`); the name is `LYN_ADMIN_EMAIL`, `LYN_ADMIN_USER`, or `admin`. While one of them is set, only this account signs in here
- a program that sends `LYN_ADMIN_TOKEN` (32 characters or more) as `X-Lyn-Admin-Token`
- while developing, for an app without accounts: whoever can open [Studio](studio.md#who-can-open-it)

A `-- @Permission` or `-- @Auth` of a function is asked here too. What is given in the console, roles and groups, is in the database and stays. Hashes of passwords and tokens are neither shown nor exported.
