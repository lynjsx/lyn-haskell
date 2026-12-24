// What a page does in the browser: context, live, components in parts that change, forms, early returns, handlers of more
// than one line, and which values reach the page at all
import { app, ask, check, done, open, rpc, same, serve, sleep } from './lib.mjs';

const dir = app('browser', {
  'ui/components/Cart.lynh': `module Ui.Components.Cart where

adder :: Text -> Component
adder label = do
  cart <- context "cart" ([] :: [Text])
  return <button class="add" onClick={cart %= (<> [label])}>{label} ({length cart})</button>

cartLine :: Component
cartLine = do
  cart <- context "cart" ([] :: [Text])
  return <p id="cart">{if null cart then "empty" else T.intercalate ", " cart}</p>

data Row = Row { label :: Text, start :: Int } deriving (Show, Eq)

counter :: Row -> Component
counter row = do
  n <- state row.start
  return <button class="count" onClick={n += 1}>{row.label}:{n}</button>
`,
  'ui/pages/index.lynh': `module Ui.Pages.Index where

import Ui.Components.Cart

-- @Page "/"
home :: Component
home = do
  shown <- state True
  names <- state ["a", "b"]
  return
    <main>
      <Adder label="tea" /><Adder label="cup" />
      <CartLine />
      <button id="rows" onClick={names =: (reverse names <> ["c"])}>rows</button>
      <button id="toggle" onClick={shown =: not shown}>toggle</button>
      <div id="list">{[ <Counter key={x} label={x} start={i} /> | (i, x) <- zip [0 ..] names ]}</div>
      <div id="raw">{if shown then <b>{unsafeHtml "<i>raw</i>"}</b> else mempty}</div>
    </main>

data Note = Note { title :: Text, body :: Text } deriving (Show, Eq)

-- @Rpc
-- @Public
saveNote :: Note -> Server [Text]
saveNote n
  | T.null n.title = invalid [("title", "Give it a title")]
  | otherwise = pure [n.title, T.toUpper n.body]

-- @Page "/form"
form :: Component
form = do
  title <- state ""
  body <- state ""
  sent <- state ([] :: [Text])
  problem <- state ""
  busy <- state False
  steps <- state ([] :: [Int])
  n <- state 1
  let save = do
        busy =: True
        r <- attempt (call (saveNote Note { title, body }))
        case r of
          Left e -> problem =: e
          Right l -> do { sent =: l; problem =: ""; title =: "" }
        busy =: False
      twiceN = n * 2
      take' a b = do
        n =: 0
        steps =: [a, b, n]
      many = do
        let before = n
        n =: n + 1
        n =: n * 10
        steps =: [before, n]
        forM_ [1, 2, 3] $ \\k -> steps %= (<> [k * before])
        when (before > 100) $ steps =: []
  return
    <form onSubmit={save}>
      <input name="title" value={title} onInput={\\e -> title =: targetValue e} />
      <textarea name="body" value={body} onInput={\\e -> body =: targetValue e} />
      <button disabled={busy || T.length title > 10}>Send</button>
      <p id="sent">{T.unwords sent}</p>
      <p id="problem">{problem}</p>
      <button type="button" id="many" onClick={many}>many</button>
      <p id="steps">{tshow steps}</p>
      <button type="button" id="taken" onClick={take' n twiceN}>taken</button>
    </form>

data Secret = Secret { code :: Text, plain :: Text, owner :: Text } deriving (Show, Eq)

-- @Page "/secret"
secret :: Component
secret = do
  admin <- (== "yes") <$> Http.query "admin"
  open <- state False
  let s = Secret "TOP-SECRET-1" "plain text" "the owner"
      money = "TOP-SECRET-2" :: Text
      list = ["TOP-SECRET-3"] :: [Text]
  return
    <main>
      <button onClick={open =: not open}>open</button>
      {if admin && open then <b>{s.code}</b> else mempty}
      {if open then (if admin then <i>{money}</i> else <u>no</u>) else mempty}
      {case admin of { True | open -> <em>{T.concat list}</em>; _ -> <s>{s.plain}</s> }}
      {[ <q>{money}{tshow open}</q> | admin ]}
    </main>

-- @Page "/early"
early :: Component
early = do
  ok <- state False
  n <- state 3
  if not ok then return <button id="go" onClick={ok =: True}>start</button> else do
    let twice = n * 2
    return <main><b>{twice}</b><button id="up" onClick={n -= 1}>less</button></main>

-- @Page "/live"
votes :: Component
votes = do
  n <- live "votes" (0 :: Int)
  names <- liftIO (pure ["x"])
  return <main><b>{n}</b>{names :: [Text]}</main>

-- @Rpc
-- @Public
vote :: Int -> Server ()
vote n = Live.publish "votes" n

-- @Init
start :: Server ()
start = Live.allow "votes" "public"

-- @Page "/big"
big :: Component
big = do
  n <- state (9007199254740993 :: Int)
  back <- state (0 :: Int)
  return <main><b>{n}</b><i>{back}</i><button onClick={do { n += 1; back =: same n }}>more</button></main>

-- @Rpc
-- @Public
same :: Int -> Server Int
same n = pure n

-- @Rpc
-- @Public
double :: Int -> Server Int
double n = pure (n * 2)

-- Lyn has a function of this name; the file's own one counts
classes :: [Text] -> Text
classes = T.intercalate "+"

-- @Page "/passed"
passed :: Component
passed = do
  got <- state ([] :: [Int])
  return <main><b>{classes ["a", "b"]}</b><i>{got}</i><button onClick={do { l <- forM [1, 2] double; got =: l }}>double</button></main>
`,
});
const s = await serve(dir);

let p = await open(s, '/');
await p.click(p.all('.add')[0]);
same([p.text('#cart'), ...p.all('.add').map(e => e.textContent)], ['tea', 'tea (1)', 'cup (1)'], 'one context for all components');
await p.click(p.all('.add')[1]);
same(p.text('#cart'), 'tea, cup', 'and each may change it');
same(p.all('.count').map(e => e.textContent), ['a:0', 'b:1'], 'components in a list, each with its state');
await p.click(p.all('.count')[0]); await p.click(p.all('.count')[0]);
await p.click('#rows');
same(p.all('.count').map(e => e.textContent), ['b:1', 'a:2', 'c:2'], 'by its key each keeps its state when the order changes');
same(p.bare(p.find('#raw')), '<b><lyn-html style="display:contents"><i>raw</i></lyn-html></b>', 'markup as text');
await p.click('#toggle'); await p.click('#toggle');
same(p.bare(p.find('#raw')), '<b><lyn-html style="display:contents"><i>raw</i></lyn-html></b>', 'and drawn by the browser');
same(p.errors, [], 'no errors'); p.close();

p = await open(s, '/passed');
await p.click('button'); await p.idle(60);
same([p.text('b'), p.text('i'), p.errors], ['a+b', '24', []], 'a server function that is passed on, and an own name'); p.close();
p = await open(s, '/form');
await p.submit('form'); await p.idle(60);
same(p.text('#problem'), 'title: Give it a title', 'what the function says no to');
await p.type('[name=title]', 'Milk'); await p.type('[name=body]', 'two');
await p.submit('form'); await p.idle(60);
same([p.text('#sent'), p.text('#problem'), p.find('[name=title]').value], ['Milk TWO', '', ''], 'a record goes to the server, a list comes back');
await p.click('#many'); await p.idle(20);
same(p.text('#steps'), '[1,20,1,2,3]', 'state in a handler is read when the line runs, a let keeps it');
await p.click('#taken'); await p.idle(20);
same(p.text('#steps'), '[20,40,0]', 'a function of a handler gets state as it was when it was called');
await p.type('[name=title]', 'much too long a title');
check(p.find('form button').disabled, 'an attribute follows');
same(p.errors, [], 'no errors'); p.close();

for (const admin of ['', 'yes']) {
  p = await open(s, `/secret?admin=${admin}`);
  for (const n of [1, 2, 3]) same(p.html.includes(`TOP-SECRET-${n}`), admin === 'yes', `secret ${n} is ${admin ? '' : 'not '}in the page`);
  check(!p.html.includes('the owner'), 'a field that nothing uses never is');
  await p.click('button');
  same(p.bare(p.find('main')).replace(/<button.*?<\/button>/, ''), admin ? '<b>TOP-SECRET-1</b><i>TOP-SECRET-2</i><em>TOP-SECRET-3</em><q>TOP-SECRET-2True</q>' : '<u>no</u><s>plain text</s>', 'and what is shown');
  same(p.errors, [], 'no errors'); p.close();
}

p = await open(s, '/early');
await p.click('#go');
same(p.text('b'), '6', 'after an early return the rest is drawn by the browser');
await p.click('#up');
same(p.text('b'), '4', 'and goes on');
same(p.errors, [], 'no errors'); p.close();

p = await open(s, '/live');
same((await rpc(s, 'Ui.Pages.Index.vote', [5])).status, 200, 'publish');
await p.window.__lyn.live.refresh(); await p.idle(30);
same(p.text('b'), '5', 'live');
same(p.errors, [], 'no errors'); p.close();

p = await open(s, '/big');
same(p.text('b'), '9007199254740993', 'a whole number that JavaScript has no exact number for');
await p.click('button'); await p.idle(50);
same([p.text('b'), p.text('i')], ['9007199254740994', '9007199254740994'], 'stays exact, there and back');
same(p.errors, [], 'no errors'); p.close();
await s.stop();
done('browser');
