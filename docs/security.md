# Security

Lyn Haskell is **incubating: early, not security-reviewed, may change**. Nobody from outside has looked at it. Don't put it where a mistake would be expensive. Report a problem privately: see [SECURITY.md](../SECURITY.md).

## Before the app is on the internet

1. `lynh build`, and run that: no GHC and no sources on the server.
2. `APP_ENV=production`, and an `APP_KEY` from `openssl rand -hex 32`. The app doesn't start with a missing or short key.
3. TLS, from a web server in front of the app, and `TRUSTED_PROXIES` for its address.
4. `LYN_ADMIN_PASSWORD`, if somebody should use [Lyn Admin](admin.md) with a password: a long one.
5. `lynh list`: who may use which page, route and function? A page or route without a guard is open to all.
6. A user of its own for the server. The database and `storage/` can be read by that user only.

### Behind a web server

The app listens on `127.0.0.1` and speaks plain HTTP. The web server has to tell it who asks for what:

```nginx
location / {
  proxy_pass http://127.0.0.1:8080;
  proxy_set_header Host $host;
  proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
  proxy_set_header X-Forwarded-Proto $scheme;
}
```

With `TRUSTED_PROXIES=127.0.0.1` the app believes these headers, and only from there: cookies become `Secure`, limits count for the visitor and not for the proxy. Without it everybody is `127.0.0.1` for the limits.

## What Lyn does, and what is yours

- **Text on a page** is escaped, and addresses in attributes are checked. Yours: `unsafeHtml` and `Http.respond` take what you give them.
- **Every function for the browser** says who may call it. Yours: whether *this* order is one of *this* customer. Ask the database for `id` and `user_id` together.
- **Arguments** have the type that you declared. Yours: how long a text is, and whether a number makes sense.
- **SQL values** are sent apart from the statement. Yours: never put a value into the text of a statement.
- **A page of another site** can't make a visitor's browser change something here. Yours: a `GET` must not change anything.
- **What a page gets** can be read by its visitor: all of a state, contexts, and the values that handlers and the changing parts of the markup use. What stands behind a condition that the server can decide isn't sent when the answer is no: with `if admin && n > 0 then <b>{secret}</b> else mempty` a guest gets nothing of `secret`. The condition may stand in a `let`, too. Of rows that a changing part goes through with `[ ... | r <- rows ]`, the fields it doesn't use go out empty; one that can't be empty, such as `Red | Green`, goes out as it is. With `filter`, `map` or `length` over the rows in a changing part, all their fields go out: do that in a `let` that uses no state, or on the server. A field `passwordHash` or `password_hash` never goes to a page. Yours: the value of a state. Write `rows <- state (if admin then allRows else [])`, or leave the fields out of the query. The code of a function that the browser runs is in the page's scripts for everybody, with the texts in it.
- **Scripts of others**: the header `Content-Security-Policy` forbids frames, plugins and another `<base>`, and says nothing about scripts. Yours, if you want more: `Http.setHeader "Content-Security-Policy" "..."`.

## Haskell and C

The server is written in C and comes from Lyn C, with the changes in [host/CHANGES.md](../host/CHANGES.md); the app is Haskell. An exception, an `error` or a pattern that doesn't match ends one request with a 500, and the text goes to the log; the server goes on. `tests/test_security.mjs`, which other ports of Lyn have too, asks a real server for what a stranger, another site, a former member or a colleague may not get: guards at every door, sessions, live channels, requests of other sites, odd requests, redirects, uploads, secrets in Studio, the sign-in of the console. `tests/test_same.mjs` compares escaping and values on both sides.
