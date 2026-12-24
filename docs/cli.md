# Commands and settings

## lynh

| | |
|---|---|
| `lynh new DIR [--template=default\|minimal\|api\|saas] [--ext=lynh\|lhas]` | a new project, see [its folders](project-structure.md) |
| `lynh dev [DIR] [--port N] [--host A]` | the server, which shows each change as you save |
| `lynh serve [DIR] [--port N] [--host A]` | compiles once and serves |
| `lynh check [DIR] [--json]` | compiles everything and names every mistake with its file and line |
| `lynh build [DIR] [--out DIR]` | a folder that runs without GHC, see [below](#a-built-app) |
| `lynh list [DIR] [--json]` | pages, routes and functions, and who may use them |
| `lynh migrate [DIR] [--rollback]` | runs the [migrations](database.md) that haven't run; `--rollback` undoes the last ones |
| `lynh make:page NAME`, `make:component`, `make:api`, `make:job`, `make:migration` | a new file to begin with, in the project's folder |
| `lynh queue:work [DIR] [--once]`, `lynh queue:stats [DIR]` | does the [jobs](queue-and-schedule.md), counts them |
| `lynh schedule:list [DIR]`, `lynh schedule:run NAME [DIR]` | the functions with `-- @Schedule` |
| `lynh ui:list`, `lynh ui:add NAME [DIR]` | [ready-made components](ui-components.md) |
| `lynh clear [DIR]` | deletes the cache folder `.lyn-cache`, or what Lyn made in another `cache` folder; never a file of the app |
| `lynh lsp` | the language server for [editors](editors.md) |
| `lynh version`, `lynh help` | |

## A built app

`lynh build my-app` compiles with optimisation and makes `my-app/build/` with one program `app` and what it needs. It runs on computers with the same system and processor, without GHC and without Lyn; SQLite must be there.

```bash
cd build
APP_ENV=production APP_KEY="$(openssl rand -hex 32)" ./app migrate
APP_ENV=production APP_KEY="..." ./app --port 8080
```

Keep the key: another one ends all sessions. `.env` isn't copied into the folder. The program also knows `queue:work`.

## .env and the environment

What is set in the environment comes before `.env`. `Env.get "NAME" ""` reads a setting of your own.

| | |
|---|---|
| `APP_ENV` or `LYN_ENV` | `production` on a live site, `development` on yours. Any other word is taken for `production`, with one warning |
| `APP_KEY` | the key for signing; 32 characters or more. Needed in production; while developing one is made up |
| `TRUSTED_PROXIES` | addresses of the web servers in front of the app, with commas between, see [security](security.md#behind-a-web-server) |
| `LYN_ADMIN_PASSWORD`, `LYN_ADMIN_PASSWORD_HASH`, `LYN_ADMIN_EMAIL`, `LYN_ADMIN_USER`, `LYN_ADMIN_TOKEN`, `LYN_ADMIN_HOSTS` | for [Lyn Admin](admin.md) |
| `LYN_STUDIO_HOSTS` | other names of this computer that [Lyn Studio](studio.md) answers to, with commas between |
| `LYN_MAX_SECONDS` | how long one call of the app may take; 60. See [limits](limits.md#the-server) |
| `LYN_JOBS` | `off`: this server does no jobs |
| `MAIL_DRIVER`, `MAIL_FROM`, `SMTP_HOST`, `SMTP_PORT` | for [mail](mail.md) |
| `CACHE_DRIVER`, `REDIS_HOST`, `REDIS_PORT` | for the [cache](cache.md) |
