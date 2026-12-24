# Lyn Studio

`http://127.0.0.1:8080/_lyn/studio`, while developing. It looks the same in every Lyn port:

| | |
|---|---|
| Overview | what the app has, and its `.env` settings with the middle of secrets hidden |
| Routes & RPC | pages, addresses and server functions, and a place to call them |
| Components | the component graph: what each takes, what renders what, and who reads or writes each context |
| Auth & Middleware | act as another account; which guards stand before each address |
| Database | tables, a SQL runner, [migrations](database.md), the queue, the cache |
| UI & Generator | add a [ready-made component](ui-components.md) or one that others share, make a page for a table |
| Activity | live events, scheduled tasks, mail |
| Profiler | the last requests, with their queries |
| Diagnostics | what `lynh check` finds, now, and in which files |

## Who can open it

Only a visitor at this computer, while the app isn't in production: the connection comes from this computer, the address in the browser is `localhost`, `*.localhost`, `127.0.0.1` or `[::1]`, nothing says that a proxy or tunnel is in between, and the request isn't from another site. Another name of this computer, such as one in `/etc/hosts`, is allowed in `.env`: `LYN_STUDIO_HOSTS=shop.test`.

A tunnel that adds no headers, such as `ssh -R` or `ngrok tcp`, can't be told from a visitor here if it also keeps the name `localhost`. Don't lend an app that runs with `lynh dev` to others: use `lynh build` and production.

## Secrets

A setting whose name has `secret`, `pass`, `token`, `key`, `private`, `credential` or `auth` in it shows only its ends. A column that is called a password, a token, a secret or an API key shows `[hidden]`, in the tables and in the SQL runner. The profiler hides passwords, tokens and cookies. The cache tab lists keys, never values.

## SQL

The SQL runner shows the first 200 rows it gets. It runs one `SELECT` that reads, for ten seconds at most. For anything else, switch on **Allow write queries**.

## A page for a table

The generator writes a page with a table's rows, a form that adds one and **Delete** on each, into the pages folder. `Category` finds the table `category` or `categories`. When there is none, it also writes a migration that makes it: run it in the Migrations tab. Columns with a secret or a right in them (`password_hash`, `role`) are left out: write that part yourself, with a check of who may change it. The page is your own file then.

## Components of others

**Online Explorer** lists the components of a GitHub repository, shows their code, and copies one into `ui/components`. It is Haskell of somebody else that runs on your computer, so read the code first. Demos of these components don't run in this port yet, and Studio says so.
