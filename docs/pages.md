# Pages

Each file in the pages folder is a page: `ui/pages/index.lynh` is `/`, `ui/pages/shop/list.lynh` is `/shop/list`. The page is the component with the name of the file, or else the first one in it. `-- @Page "..."` gives a component any other address.

```haskell
-- ui/pages/index.lynh
import App.Shop

index :: Component
index = do
  Page.title "Shop"
  Page.description "Tea things"
  word <- Http.query "q"
  let found = filter (T.isInfixOf word . (.name)) products
  return
    <section>
      <h1>Shop</h1>
      <ul>{[ <li key={p.sku}><a href={"/products/" <> p.sku}>{p.name}</a></li> | p <- found ]}</ul>
    </section>
```

```haskell
-- ui/pages/product.lynh
import App.Shop
import Data.List (find)

-- @Page "/products/{sku}"
product :: Component
product = do
  sku <- Http.param "sku"
  case find ((== sku) . (.sku)) products of
    Nothing -> fail' 404 "There is no such product"
    Just p -> do
      Page.title p.name
      return <section><h1>{p.name}</h1><p>{formatMoney p.cents}</p></section>

-- @Page "/old-shop"
oldShop :: Component
oldShop = Http.redirect "/"
```

```haskell
-- app/shop.lynh
data Product = Product { sku, name :: Text, cents :: Int }

products :: [Product]
products = [Product "mug" "Mug" 1200, Product "pot" "Teapot" 3400]
```

- `Http.param "sku"` is a part of the address, `Http.query "q"` what stands behind the `?`; `""` if it isn't there.
- `fail' 404 "..."` ends the page with this status and text. `Http.setStatus 404` changes the status and goes on.
- `Http.redirect` goes to another page of the same site only. `Http.redirectAway` goes to another site; never give it an address from a visitor.
- A page with just the address comes first, then a file in `public/`, then a page with a `{part}`.
- A function of another file needs its import: `app/shop.lynh` is `App.Shop`. A component doesn't.

## Layouts

`layout.lynh` in the pages folder, or a component with `-- @Layout`, is around all pages. The page is its `children`.

```haskell
-- ui/pages/layout.lynh
layout :: Html -> Component
layout children = do
  Page.stylesheet "/shop.css"
  return
    <div class="site">
      <nav><a href="/">Shop</a></nav>
      <main>{children}</main>
    </div>

-- @NotFound
nowhere :: Component
nowhere = return <h1>There is no such page</h1>

-- @Page "/print"
-- @NoLayout
print' :: Component
print' = return <pre>Only this</pre>
```

`-- @NotFound` is the page for addresses that lead nowhere.

## From page to page

With `"navigation": "spa"` in `lyn.json` a click on a link of the site loads the next page into the present one: the layout stays, with its state, and so do [contexts](context.md). Without it a click loads a new page.

In a handler, `navigate "/"` goes to another page and `reload` loads this one again. After signing in or out do both, `do { navigate "/"; reload }`, so that nothing of the other account stays.
