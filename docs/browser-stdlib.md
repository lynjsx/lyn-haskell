# Haskell in the browser

Handlers, and markup that follows state, run in the browser as JavaScript that `lynh` makes from what GHC makes of your Haskell. The rest stays on the server.

```haskell
-- ui/pages/index.lynh
import App.Prices

index :: Component
index = do
  names <- state ["Ada", "Grace" :: Text]
  at <- state 0
  total <- state (0 :: Int)
  let name = names !! at
  return
    <main>
      <p id="a">{name} has {T.length name} letters</p>
      <p id="b">{thousands total} {if total > 1000 then "a lot" else "little"}</p>
      <p id="c">{T.intercalate ", " (map T.toUpper names)}</p>
      <button onClick={do
        at =: (at + 1) `mod` length names
        total =: total + sum (map discounted [350, 120, 700])
        logText "next"}>next</button>
    </main>
```

```haskell
-- app/prices.lynh
discounted :: Int -> Int
discounted n = n - n `div` 10
```

Your own functions, types and classes work on both sides, also those of other files, and so does laziness. There are:

- of the `Prelude`, `Data.List`, `Data.Maybe`, `Data.Char`, `Data.Text`, `Data.Map.Strict` and `Data.Set` most functions; `Int` with 64 bits, `Integer` without a limit, `Double`
- of Lyn: `tshow`, `readText`, `thousands`, `formatMoney`, `classes`, `urlEncode`

What isn't there is an error of `lynh check` that says which name it is. `tests/test_same.mjs` draws several hundred expressions on both sides and compares them. `readText` reads numbers and `Bool` in the browser, not other types.

## Only in handlers

| | |
|---|---|
| `x =: v`, `x += n`, `x -= n`, `x %= f`, `x <~ action` | change state |
| `when`, `unless`, `forM_`, `case`, `if`, `let`, `v <- action` | as in every `do` |
| `navigate "/x"`, `reload`, `alert t`, `confirm t`, `prompt t first` | the browser's own |
| `delay 500`, `logText t`, `focusOn "#name"`, `copyText t` | wait half a second, the console, the focus, the clipboard |
| `storageGet key`, `storageSet key t` | what the browser keeps for your site |
| `attempt action` | `Left text` when it goes wrong |
| `upload "/photos" e` | sends the files of a form, see [uploads](uploads-and-storage.md) |

Of the event: `targetValue e`, `targetChecked e`, `formValue "name" e`, `eventKey e`, `targetFiles e`, `targetScroll e`, `dragData e`, `setDragData t e`, `preventDefault e`, `stopPropagation e`, `resetForm e`.

A function that ends in `Handler` can stand at the left edge of a file and be used by several components.
