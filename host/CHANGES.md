# The server and where it comes from

The server is written in C. It is that of [Lyn C](https://github.com/lynjsx/lyn-c) **v0.4.0** (`src/`), by way of the copy
that Lyn Roc keeps, which has some corrections of its own. `sh host/update.sh PATH_TO_LYN_C NEW_TAG` merges a newer one.

Not taken: the compiler of Lyn C (`lyn_compiler.c`, `lyn_parse.*`, `lyn_component.c`, `lyn_lsp.*`), what its apps are linked
with (`lyn_rt.*`, `lyn_ops.*`, `lyn_module.h`), and the sandbox for demos (`lyn_sandbox.*`).

New here:

| File | |
|---|---|
| `lyn_hs.c`, `lyn_hs.h` | between the server and the Haskell app: what an app may ask for, and the lock that is given back while Haskell works |
| `lyn_draw.c`, `lyn_draw.h` | puts a page together from the app's markup (from Lyn Roc) |
| `lyn_tool.c` | Studio asks the command `lynh` for what only the compiler knows: `check --json`, `ast`, `graph` |
| `tools/embed.c`, `tools/host_main.c` | puts the files of `runtime/` into the program; the program for a project that has never compiled |

Changed against Lyn C v0.4.0 (comments and names of the port are left out):

| File | What and why |
|---|---|
| `lyn_project.*` | reads `app.json` instead of compiling; an app isn't loaded as a library, it is the program, and finds itself also when a new one took its place (Linux) |
| `lyn_serve.c` | looks at the file that `lynh dev` writes instead of the sources; a call that doesn't end after `LYN_MAX_SECONDS` ends the worker only |
| `lyn_eval.*` | calls Haskell functions by name instead of symbols of a library |
| `lyn_runtime.*`, `lyn_val.c`, `lyn_core.h`, `lyn_batteries.*`, `lyn_crypto.*`, `lyn_html.*`, `lyn_auth.*` | without the functions that only apps in C call |
| `lyn_db.*` | the database belongs to the server's user (0600); a second statement or a wrong number of values is an error; transactions across several calls |
| `lyn_auth.*` | a session gets its id when something is kept in it |
| `lyn_admin.c`, `lyn_admin_rbac.c` | names such as `deleteOrder` and `adminUsers` are read like `delete_order` and `admin_users`; the `role` of an account counts as one of its roles |
| `lyn_server.c`, `lyn_http.*` | the lines of the headers are counted; the last answer of a worker that ends |
| `lyn_studio.c`, `lyn_studio_ui.c`, `lyn_devtools.*` | samples, texts and the page generator in Haskell; no demos of others' components |
| `lyn_clear.c`, `lyn_activity.c` | `clear` deletes only what Lyn made in the cache folder, and nothing when that folder holds something of the app |
| `main.c` | the commands of an app: `serve`, `list`, `migrate`, `queue:*`, `schedule:*`, `ui:*`, `clear` |
