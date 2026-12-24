# Project structure and lyn.json

Every Lyn port uses the same project layout and the same `lyn.json` keys, so a Lyn app looks the same whatever language runs it.

```text
my-app/
├── lyn.json              the project's settings (below)
├── .env                  APP_ENV and a random APP_KEY; never committed
├── .gitignore            .env, the cache, storage/, database/*.sqlite*
├── ui/
│   ├── pages/            ui/pages/index.lynh is /, ui/pages/layout.lynh goes around the pages
│   └── components/       components the pages use
├── public/               static files (images, CSS, favicon), served as they are
└── database/
    ├── app.sqlite        the SQLite database (made at the first start, not in git)
    └── migrations/       migrations, run in the order of their names
```

`storage/` for [files](uploads-and-storage.md) and `.lyn-cache/` for what was compiled are made when they are needed. Server code that draws nothing often stands in `app/`: add that folder to `sources` (`["app", "ui"]`).

`lynh new my-app --template=` makes `default` (a page with state), `minimal`, `api` (addresses only) or `saas` (accounts, signing in and a page of one's own).

## Files and modules

The path of a file is the name of its module: `app/order_lines.lynh` is `App.OrderLines`. Functions and types of another file are imported (`import App.OrderLines`), components aren't. Two files can't import each other: Haskell has no circles between modules.

A source file ends in `.lynh` or in `.lhas`; they are the same kind of file. Use the one you like, or both in one project. `"extension"` in `lyn.json` says which one new files get, and `lynh new my-app --ext=lhas` starts an app with it.

## lyn.json

```json
{
    "name": "My App",
    "sources": ["ui"],
    "pages": "ui/pages",
    "components": "ui/components",
    "extension": "lynh",
    "public": "public",
    "cache": ".lyn-cache",
    "navigation": "spa",
    "database": "database/app.sqlite",
    "migrations": "database/migrations",
    "port": 8080
}
```

Every key may be left out; the default is used then. Paths are relative to the folder `lyn.json` is in.

| Key | Meaning | Default |
|---|---|---|
| `name` | The app's name: the title of pages without one, and the Admin Console's | none |
| `sources` | The source folders | the whole project |
| `pages` | The pages folder; `false` for none (`-- @Page "/x"` still works) | `ui/pages` |
| `components` | Where `lynh ui:add` and Studio put components | `ui/components` |
| `extension` | What new source files end in: `"lynh"` or `"lhas"` | `"lynh"` |
| `public` | Static files, served as they are (never dotfiles) | `public` |
| `cache` | What was compiled, the cache's files, `mail.log` | `.lyn-cache` |
| `navigation` | `"spa"`: links load the next page in the background; `"mpa"`: every link loads a whole page | `"mpa"`; new apps say `"spa"` |
| `database` | The SQLite database, or `":memory:"` | in memory |
| `migrations` | The migrations folder | `database/migrations` |
| `port` | The port, unless `--port` is given | `8080` |
| `auth` | `{ "table": "users" }`, see [signing in](auth-and-middleware.md) | none |
| `admin` | `{ "title": "...", "permission": "admin.access", "autoDiscover": true }`, see [Lyn Admin](admin.md) | |
| `lang` | The language of the pages | `en` |
| `sessionCookie` | The name of the cookie | `lyn_session` |

What has to happen when the app starts stands in a function with `-- @Init`, in any source file. `.env` is read and the database is open by then.

```haskell
-- app/start.lynh
-- @Init
start :: Server ()
start = Auth.grant "staff" ["shop.prices"]
```
