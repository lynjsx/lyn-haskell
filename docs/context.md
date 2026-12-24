# Context

A context is state that several components of a page share, such as a theme or the number of things in a cart.

```haskell
-- ui/pages/index.lynh
cartBadge :: Component
cartBadge = do
  cart <- context "cart" (0 :: Int)
  return <span class="badge">{cart} in the cart</span>

addButton :: Text -> Component
addButton name = do
  cart <- context "cart" (0 :: Int)
  return <button type="button" onClick={cart += 1}>Add {name}</button>

index :: Component
index = return
  <main>
    <CartBadge />
    <AddButton name="Mug" />
    <AddButton name="Teapot" />
  </main>
```

`context "cart" 0`: the key that the components share, written as a text, and the first value. The first component on the page says what the first value is, and all must give it the same type.

With `"navigation": "spa"` a context stays when the visitor goes to another page. It is gone after a reload: what has to last belongs into the [session](auth-and-middleware.md#the-session) or the [database](database.md).
