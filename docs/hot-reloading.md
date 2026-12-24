# While you write

`lynh dev` looks at your files, keeps GHC loaded and compiles what changed:

- A new program of the app takes over in a second or two. Requests wait for it.
- Open pages load the change; where only markup or handlers changed, the state of the components stays.
- With a mistake, the page shows it with its file and line, and goes on when it is mended.
- A change of `lyn.json` or `.env` starts the app again.

In production, and in a built app, nothing of this is there.

A session stays when the app starts again, if `database` names a file. State in the browser is gone after a reload of the page.
