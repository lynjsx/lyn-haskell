# Security policy

Lyn Haskell 0.1.0 is **incubating: early, not security-reviewed, may change**. Don't use it where a mistake would be
expensive.

## Reporting a vulnerability

Please report security problems privately, not in a public issue or pull request: **Security** tab of this repository on
GitHub > **Report a vulnerability**. Include the version or commit, and a small `.lynh` app that shows it.

## Supported versions

Fixes go into the `main` branch. There is no release yet.

## Scope

The compiler (`compiler/`), the library (`lib/`), the server (`host/`), the browser's part (`runtime/dist`, `rt/`), Lyn
Studio and Lyn Admin. What an app has to do itself is in [docs/security.md](docs/security.md).
