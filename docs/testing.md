# Testing an app

`lynh check` compiles the whole app and is a good first test: types, markup, guards and the browser's part are all looked at. It gives 1 when something is wrong.

There is no library for tests of an app. What works well is to start the server and ask it, with any tool:

```bash
lynh check my-app
lynh serve my-app --port 8099 &
server=$!
sleep 10
curl -fsS http://127.0.0.1:8099/ | grep "It works"
curl -fsS http://127.0.0.1:8099/_lyn/rpc -H 'X-Lyn-Rpc: 1' -H 'Content-Type: application/json' \
  -d '{"fn":"Ui.Pages.Index.orderTickets","args":[3]}'
kill $server
```

A function for the browser has the name `Module.function` there. The answer is `{"ok":true,"result":...}`, or `{"ok":false,"error":"..."}`.

For pages with state, [jsdom](https://github.com/jsdom/jsdom) is enough for most things: `tests/lib.mjs` in this repository opens a page of the server in it, clicks and types.
