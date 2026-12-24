# Components

A component is a function that gives a `Component`. It is used as a tag, with a capital letter: `greeting` is `<Greeting>`.

```haskell
-- ui/components/greeting.lynh
greeting :: Text -> Maybe Int -> Html -> Component
greeting name visits children = do
  let often = maybe "" (\n -> " (" <> tshow n <> " visits)") visits
  return
    <section class="greeting">
      <h2>Hello, {name}{often}!</h2>
      {children}
    </section>
```

```haskell
-- ui/pages/index.lynh
index :: Component
index = return
  <main>
    <Greeting name="Ada" visits={3}><p>Welcome back.</p></Greeting>
    <Greeting name="Grace" />
  </main>
```

- The attributes are the parameters, by name. A `Maybe` may be left out, and a text or number written there needs no `Just`. `children`, what stands between the tags, may be left out too. Anything else that is missing or that there isn't is an error.
- With many of them take one record: `card :: Card -> Component`, and the attributes are its fields.
- A component of another file is found by its name; there is nothing to import.

## Markup

| | |
|---|---|
| `{value}` | text, a number, a `Maybe`, a list or markup. Text is escaped |
| `{unsafeHtml text}` | markup from a text. Everything in it must be your own |
| `class={if on then "active" else ""}` | a value for an attribute; `classes ["card", ...]` joins those that aren't empty |
| `disabled={count == 0}` | without the attribute when it is `False` |
| `{if a then <b>yes</b> else mempty}` | a condition; `case` works too |
| `{[ <li key={x.id}>{x.name}</li> \| x <- items ]}` | a list. The `key` says which row is which when rows move |
| `<>...</>` | several elements without one around them |

What stands in braces is Haskell, checked by GHC, and errors name the line of your file. Addresses such as `javascript:` don't get into `href` and the like. Values can't be put into `<script>` or into the text of an event; both are errors.

## State

```haskell
-- ui/pages/notes.lynh
data Note = Note { text :: Text, urgent :: Bool } deriving (Show, Eq)

-- @Rpc
-- @Public
saveNote :: Text -> Server Note
saveNote t
  | T.null (T.strip t) = fail' 422 "A note needs a text."
  | otherwise = pure (Note (T.strip t) False)

counter :: Int -> Component
counter start = do
  n <- state start
  let twice = n * 2
  return
    <p class="counter">
      <output>{n} x 2 = {twice}</output>
      <button type="button" onClick={n =: n + 1}>+</button>
    </p>

notes :: Component
notes = do
  list <- state [Note "Water the plants" True, Note "Read a book" False]
  onlyUrgent <- state False
  draft <- state ""
  let shown = [ n | n <- list, n.urgent || not onlyUrgent ]
      add = do
        saved <- saveNote draft
        list %= (++ [saved])
        draft =: ""
  return
    <main>
      <Counter start={1} />
      <Counter start={10} />
      <label><input type="checkbox" checked={onlyUrgent} onChange={\e -> onlyUrgent =: targetChecked e} /> only urgent</label>
      <ol>{[ <li key={n.text} class={if n.urgent then "urgent" else ""}>{n.text}</li> | n <- shown ]}</ol>
      <form onSubmit={add}>
        <input name="text" value={draft} onInput={\e -> draft =: targetValue e} />
        <button>Add</button>
      </form>
    </main>
```

- `n <- state first` makes a value the page follows. Every use of a component has its own state.
- `twice` and `shown` are worked out of state, so they follow too. Every other value is worked out once, on the server.
- In a handler `x =: value` sets state, `x += 1` and `x -= 1` count, and `x %= f` changes it with a function. Outside of handlers this is an error.
- `x =: saveNote draft` takes what a server function answers; `x <~ action` does so for any other action, such as `x <~ prompt "Name?" ""`.
- A handler waits for the server by itself. If the server refuses, the handler ends there, and the visitor sees the server's text. `attempt` catches it: `r <- attempt (call (saveNote draft))` gives `Left text` or `Right note`.
- `add` is a handler with a name. It may take arguments.
- A form with `onSubmit` isn't sent by the browser; you needn't stop it.
- State is of any type with `Wire`: numbers, texts, `Bool`, lists, `Maybe`, tuples, `Map`, and your own `data`, which gets `Wire` by itself.
- What the server knows and the page doesn't show isn't sent. All of a state is sent, shown or not.
- A prop is given once. A component with state of its own can't get a value that changes in the browser: use a [context](context.md).

Events: `onClick`, `onInput`, `onChange`, `onSubmit`, `onKeyDown`, `onFocus`, `onBlur`, `onDragStart`, `onDrop` and the browser's other ones, on tags of HTML. The handler is an action, or a function of the event: `\e -> ...`. What can stand in it: [Haskell in the browser](browser-stdlib.md).
