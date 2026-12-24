# Getting started

Lyn Haskell is version 0.1.0 and **incubating: early, not security-reviewed, may change**.

## What you need

- [GHC](https://www.haskell.org/ghc/) **9.10.3**: `ghcup install ghc 9.10.3 --set`. Other versions haven't been tried. Only packages that come with GHC are used.
- A C compiler, `make` and SQLite with its headers. macOS has them with the command line tools; on Ubuntu `apt install build-essential libsqlite3-dev`.

```bash
git clone https://github.com/lynjsx/lyn-haskell
cd lyn-haskell
make
./bin/lynh new my-app
./bin/lynh dev my-app     # http://127.0.0.1:8080
```

`make` takes some minutes, once. After that a change of an app is on the page in a second or two.

## A page

```haskell
-- ui/pages/index.lynh
index :: Component
index = do
  Page.title "Tickets"
  quantity <- state 2
  answer <- state ""
  let total = quantity * 25
  return
    <main>
      <button disabled={quantity == 0} onClick={quantity =: quantity - 1}>less</button>
      <b>{quantity}</b>
      <button onClick={quantity += 1}>more</button>
      <p>Total: {total}</p>
      <button onClick={answer =: orderTickets quantity}>Order</button>
      <p>{answer}</p>
    </main>

-- @Rpc
-- @Public
orderTickets :: Int -> Server Text
orderTickets n
  | n < 1 || n > 20 = fail' 422 "Between 1 and 20 tickets"
  | otherwise = pure ("Ordered: " <> tshow n)
```

What happens here:

- `index` runs on the server and makes the whole page. The browser gets JavaScript for the parts that change, and only for them.
- `state` makes a value that the page follows. Nothing else does. It reads as the plain value: `quantity * 25` is an `Int`, and `total` follows `quantity`.
- `=:` in a handler gives it a new value; `+=` and `-=` count.
- `orderTickets` runs on the server. `-- @Rpc` says that the page may call it, `-- @Public` that everybody may. Without a line that says who, it isn't compiled.
- There is no `module` line and no import: Lyn's names, `Data.Text` as `T`, `Data.Map.Strict` as `Map`, `Data.Set` as `Set` and `OverloadedStrings` are there. You can write imports as in any Haskell file.

## Where things are

| | |
|---|---|
| `ui/pages/*.lynh` | pages and layouts |
| `ui/components/*.lynh` | components |
| `app/`, `api/`, `jobs/` | everything else, when `sources` in `lyn.json` names the folder |
| `public/` | files that everybody can open |
| `database/migrations/*.sql` | the tables of the database |
| `lyn.json` | settings, see [project structure](project-structure.md) |
| `.env` | secrets; it isn't in git |
| `.lyn-cache/` | what `lynh` builds; it can be deleted |

Then: [pages](pages.md), [components](components.md), [server functions](endpoints.md), [database](database.md), [signing in](auth-and-middleware.md). `lynh check` compiles everything and names every mistake with its line.
