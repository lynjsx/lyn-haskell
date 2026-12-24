# Lyn Haskell

Web pages, server functions and browser code in one `.lynh` file, written in Haskell. The server sends finished HTML; the
parts of a page that follow state are compiled to JavaScript, so a click needs no trip to the server. It is a port of the
[Lyn](https://lynjsx.com) framework.

**In development. There is no release yet, nobody has reviewed its security, and anything may change.** Don't put it on the
internet.

```haskell
module Ui.Pages.Index where

data Item = Item { itemId :: Int, itemName :: Text } deriving (Show, Eq)

listItems :: IO [Item]
listItems = pure [Item 1 "Concert", Item 2 "Theatre"]

-- @Page "/"
tickets :: Component
tickets = do
  quantity <- state 2
  answer   <- state ""
  items    <- liftIO listItems
  let label = if quantity > 1 then "tickets" else "ticket" :: Text
  return
    <main>
      <b>{quantity}</b> {label}
      <button onClick={quantity =: quantity + 1}>more</button>
      <input value={answer} onInput={\e -> answer =: targetValue e} />
      <button onClick={answer =: orderTickets quantity}>Order</button>
      {if answer /= "" then <p>{answer}</p> else mempty}
      <ul>{[ <li key={itemId i}>{itemName i}</li> | i <- items ]}</ul>
    </main>

-- @Rpc
-- @Public
orderTickets :: Int -> Server Text
orderTickets n
  | n < 1 || n > 10 = fail' 422 "Between 1 and 10 tickets"
  | otherwise = pure (tshow n <> " tickets ordered")
```

- `state` makes a value that the page follows. It reads as the plain value, and what a `let` works out from it follows too.
- `=:` gives it a new value, in a handler only. A server function with `-- @Rpc` is called there like any other function.
- `-- @Public`, `-- @Auth` or `-- @Permission "..."` says who may call it. A function that says nothing doesn't compile.
- `listItems` runs on the server only. The page gets the values that its browser part can show, and no others.

## Build it

You need GHC 9.10.3 with `ghc` on your PATH (`ghcup install ghc 9.10.3 --set`), a C compiler, `make` and SQLite with its
header files. Only packages that come with GHC are used. Node.js is needed for the tests of Lyn itself, not for apps.

```sh
git clone https://github.com/lynjsx/lyn-haskell
cd lyn-haskell
make
./bin/lynh new my-app
./bin/lynh dev my-app
```

Then open http://127.0.0.1:8080. `lynh dev` shows a change after a second or two. Apps need this folder and GHC while you
develop; `./bin/lynh build my-app` makes a folder with one program that runs without both. `./bin/lynh help` lists the rest.

The tests:

```sh
npm ci
make test
```

It is written on macOS with Apple silicon, and only tried there. Linux is meant to work and hasn't been tried.

## What works

- Markup in Haskell: components with parameters or a record, lists with keys, `if`, `case`, early returns.
- State, handlers, forms, shared state (`context`), values pushed by the server (`live`).
- Haskell in the browser with the same result as on the server: 64-bit `Int`, `Integer`, `Double`, `Text`, your own types and
  classes, and most of Prelude, Data.List, Data.Maybe, Data.Char, Data.Text, Data.Map and Data.Set. What isn't there is a
  compile error. A test draws several hundred expressions on both sides and compares them.
- Errors at their line in the `.lynh` file, also those of GHC.
- Pages, endpoints, server functions, SQLite, migrations, sessions, passwords, roles and permissions, jobs.
- `lynh new`, `dev`, `serve`, `check`, `build`, `list`, `migrate`, `make:*`, `ui:add`, and a language server.
- Lyn Studio while developing (`/_lyn/studio`) and the Admin Console (`/_lyn/admin`).
- `.lhas` works wherever `.lynh` does.

The [guides](docs/README.md) have more, and `examples/` three apps: a site, a small board and a kanban board with accounts.

## What is missing

- Source maps, and the attribute `permission="..."` of the other ports.
- The examples roster, coop and forum of the other ports. The larger tests that Lyn C has for its server.
- Demos of others' components in Studio.
- The runtime for the browser is large: 400 KB, 60 KB compressed.
- A loop inside a compiled library function that never allocates, such as `length (cycle [1])`, can't be interrupted. The
  server's worker is restarted after `LYN_MAX_SECONDS` (60), and requests that run at that moment fail.

## How it is made

`compiler/` is the command and the compiler, in Haskell: it turns markup into Haskell, runs GHC as a library, and makes
JavaScript from GHC's Core. `lib/` is what apps import, `rt/` is Haskell's base for the browser, and `host/` is the web server, in C,
taken from Lyn C.

MIT license.
