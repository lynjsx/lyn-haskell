# Limits

Lyn Haskell is version 0.1.0 and **incubating: early, not security-reviewed, may change**. This page says what isn't there, and what behaves in a way you might not expect.

It is made with **GHC 9.10.3** and uses GHC as a library, so another version won't do. It is built and tested on macOS with Apple silicon.

## Not there

- **Source maps**: an error in the browser names the component and the kind of handler, not the line
- **The attribute `permission="..."`**: use `Auth.isAllowed` and `if`
- **Signing in with other services** (OAuth, OpenID, SAML), a second factor
- **Requests to other servers**: GHC comes without an HTTP client
- **Databases** other than SQLite; a builder for queries, models
- **Storage** on other computers (S3); work on pictures
- **Mail** with an encrypted connection, a sign-in at the mail server, HTML or attachments
- **Middleware** of your own, settings for CORS
- **Packages from Hackage** in an app: only those that come with GHC and that Lyn itself uses (`base`, `text`, `containers`)
- **Demos** of others' components in Studio
- **Windows**

## The server

| | |
|---|---|
| Address of a request | 8 KB |
| Headers | 32 KB, 100 of them |
| Body | 1 MB, JSON at most 64 levels deep; with files 50 MB, in memory |
| Connections at the same time | 256, of these 128 for live values |
| Time for one call of the app | 60 s (`LYN_MAX_SECONDS`) |
| Calls of functions in one request | 100 |
| Sessions | 12 hours without a visit, 7 days at most |

- Requests run at the same time, on two processors at most. A database transaction holds the others back until it ends.
- A call that takes longer than `LYN_MAX_SECONDS` is stopped, and who asked gets a 500. A loop that never allocates memory inside a compiled library function, such as `length (cycle [1])`, can't be stopped by itself: the process that serves the app is replaced then, and requests that run at that moment fail.
- HTTP/1.1. No TLS, no HTTP/2, no compression: that is the work of the web server in front of it.
- Limits, the cache in memory and live channels belong to one process.

## In the browser

- The runtime is 400 KB, 60 KB compressed: Haskell's numbers, texts, lists and maps are in it.
- A recursion about ten thousand calls deep that isn't a loop overflows the browser's stack. The handler ends with an error; the page stays.
- `readText` reads numbers and `Bool` only. `Data.Map` is slower than on the server with thousands of keys.
- A `Double` is shown without `.0` in markup (`2`), and by `tshow` as Haskell does (`2.0`), on both sides.
- `sin`, `cos`, `exp`, `log`, `**` and the like may differ in the last digit between the server and the browser: each takes them from its own system.
- `Int` overflows as in Haskell, at 64 bits; `Integer` doesn't.
- A component that has state of its own, and gets something between its tags that changes in the browser, is an error of the page.
