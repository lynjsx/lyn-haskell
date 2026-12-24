// What the server ruled out stays on the server: a condition that reads no state is decided there, and what only the
// other side needs is nowhere in the page. Each case is drawn for a guest and for an admin, and the whole answer is
// searched. In jsdom each case then goes through the states and must show what the server shows for them.
//   node tests/test_secrets.mjs [case ...]
import { app, ask, check, done, open, rpc, run, same, serve } from './lib.mjs';

const NEXT = '<button onClick={n =: (if n == 2 then 0 else n + 1)}>next</button>';
const OUT = `<div><b>{v}</b>${NEXT}</div>`, NO = `<p>no${NEXT}</p>`, YES = `<p>{secret}${NEXT}</p>`;
const ROWS = 'rows <- rowsOf at\n  ';
const M = 'm <- state ""\n  ', back = x => `return ${x}`;
/** Each must show the secret to an admin for some n */
const CASES = {
  value: `let v = if admin then secret else "no"\n  ${back(`<div>{n}<b>{v}</b>${NEXT}</div>`)}`,
  valueNot: `let v = if not admin then "no" else secret\n  ${back(`<div>{n}<b>{v}</b>${NEXT}</div>`)}`,
  and: back(`<div>{if admin && n > 0 then ${YES} else ${NO}}</div>`),
  andBack: back(`<div>{if n > 0 && admin then ${YES} else ${NO}}</div>`),
  brackets: back(`<div>{if (n > 0) && ((admin)) then ${YES} else ${NO}}</div>`),
  or: back(`<div>{if not admin || n == 0 then ${NO} else ${YES}}</div>`),
  orBack: back(`<div>{if n == 0 || not admin then ${NO} else ${YES}}</div>`),
  not: back(`<div>{if not (not admin || n == 0) then ${YES} else ${NO}}</div>`),
  nested: back(`<div>{if admin then (if n > 0 then <b>{secret}</b> else mempty) else mempty}${NEXT}</div>`),
  nestedBack: back(`<div>{if n > 0 then (if admin then <b>{secret}</b> else mempty) else mempty}${NEXT}</div>`),
  inText: back(`<div>{show n <> " " <> (if admin && n > 0 then T.unpack secret else "no")}${NEXT}</div>`),
  attribute: back(`<div><b title={if admin && n > 0 then secret else "no"}>x</b>${NEXT}</div>`),
  attributeBack: back(`<div>{if n > 0 && admin then <b title={secret}>x</b> else mempty}${NEXT}</div>`),
  always: back(`<div>{if admin then <b>{secret}{n}</b> else mempty}${NEXT}</div>`),
  handler: M + back(`<div>{n}{m}{if admin then <u onClick={m =: secret}>s</u> else mempty}${NEXT}</div>`),
  handlerIf: M + back(`<div>{n}{m}<u onClick={if admin then m =: secret else pure ()}>s</u>${NEXT}</div>`),
  handlerWhen: M + back(`<div>{n}{m}<u onClick={when admin (m =: secret)}>s</u>${NEXT}</div>`),
  local: `let on = admin && n > 0\n  ${back(`<div>{if on then ${YES} else ${NO}}</div>`)}`,
  localNot: `let off = not admin || n == 0\n  ${back(`<div>{if not off then ${YES} else ${NO}}</div>`)}`,
  localOfLocal: `let a = admin && n > 0\n      b = not a\n      c = not b\n      v = if c then secret else "no"\n  ${back(OUT)}`,
  chosen: `let on = if admin then n > 0 else False\n      v = if on then secret else "no"\n  ${back(OUT)}`,
  isTrue: `let on = admin && n > 0\n      v = if on == True then secret else "no"\n  ${back(OUT)}`,
  notFalse: `let on = admin && n > 0\n      v = if on /= False then secret else "no"\n  ${back(OUT)}`,
  guards: `let v | not admin = "no"\n        | n > 0 = secret\n        | otherwise = "none"\n  ${back(OUT)}`,
  role: back(`<div>{if role == "admin" && n > 0 then secret else "no"}${NEXT}</div>`),
  matched: back(`<div>{case role of { "admin" -> if n > 0 then secret else "no"; _ -> "no" }}${NEXT}</div>`),
  user: back(`<div>{case who of { Nothing -> <p>{n}no</p>; Just w -> <p>{n}{w.name}</p> }}${NEXT}</div>`),
  field: `row <- rowOf at\n  ${back(`<div>{row.id}{if admin && n > 0 then <b>{row.hidden}</b> else mempty}${NEXT}</div>`)}`,
  fieldAlways: `row <- rowOf at\n  ${back(`<div>{if n > 0 then <i>{row.id}</i> else mempty}{if admin then <b>{row.hidden}{n}</b> else mempty}${NEXT}</div>`)}`,
  // all of a state is in the page: the condition belongs into its value
  state: `found <- rowOf at\n  row <- state (if admin then found.hidden else "")\n  ${back(`<div>{n}{if admin then <b>{row}</b> else mempty}${NEXT}</div>`)}`,
  list: `found <- rowsOf at\n  rows <- state (if admin then found else [])\n  ${back(`<div>{n}{[ <i key={r.id}>{r.id}{if admin then <b>{r.hidden}</b> else mempty}</i> | r <- rows ]}${NEXT}</div>`)}`,
  compared: `code <- state ("x" :: Text)\n  ${back(`<div>{if admin && code == secret then "right" else "no" :: Text}<i onClick={code =: "y"}>c</i>{if admin then <b>{secret}</b> else mempty}${NEXT}</div>`)}`,
  worked: `let label = secret <> " " <> T.pack (show n)\n  ${back(`<div>{n}{if admin then <b>{label}</b> else mempty}${NEXT}</div>`)}`,
  workedBoth: `let label = secret <> " " <> T.pack (show n)\n  ${back(`<div>{if admin && n > 0 then <b>{label}</b> else mempty}{if n > 1 && admin then <i title={label}>i</i> else mempty}${NEXT}</div>`)}`,
  action: M + `let tell = m =: secret\n  ${back(`<div>{n}{m}{if admin then <u onClick={tell}>t</u> else mempty}${NEXT}</div>`)}`,
  actionRow: M + `let tell x = m =: secret <> T.pack (show (x :: Int))\n  ${back(`<div>{n}{m}{if n >= 0 && admin then <p>{[ <u key={x} onClick={tell x}>t</u> | x <- [1, 2] ]}</p> else mempty}${NEXT}</div>`)}`,
  handlerLocal: M + back(`<div>{n}{m}<u onClick={do { let { may = admin && n > 0 }; when may (m =: secret) }}>s</u>${NEXT}</div>`),
  handlerElse: M + back(`<div>{n}{m}<u onClick={if not admin || n == 0 then m =: "no" else m =: secret}>s</u>${NEXT}</div>`),
  rowsOfServer: ROWS + back(`<div>{if n >= 0 then <ul>{[ <li key={r.id}>{r.id}{if admin && n > 0 then <b>{r.hidden}</b> else mempty}</li> | r <- rows ]}</ul> else mempty}${NEXT}</div>`),
  rowsAsked: ROWS + back(`<div>{if n >= 0 then <ul>{[ <li key={r.id}>{if n > 0 && admin && r.id == 5 then <b title={r.hidden}>x</b> else mempty}</li> | r <- rows ]}</ul> else mempty}${NEXT}</div>`),
  rowsAround: ROWS + back(`<div>{if admin && n > 0 then <ul>{[ <li key={r.id}>{r.hidden}{n}</li> | r <- rows ]}</ul> else mempty}${NEXT}</div>`),
  // the outer condition is asked first: the inner one counts on it
  order: back(`<div>{if isJust who then (if (fromJust who).role == "admin" && n > 0 then <b>{secret}</b> else mempty) else mempty}${NEXT}</div>`),
  orderLocal: `let label = secret <> T.pack (show n)\n      him = fromJust who\n  ${back(`<div>{if isJust who then (if him.role == "admin" && n > 0 then <b>{label}</b> else mempty) else mempty}${NEXT}</div>`)}`,
  used: `let label = secret <> T.pack (show n)\n      longer = label <> "!"\n  ${back(`<div>{if admin then <b>{longer}{longer}</b> else mempty}{if n > 0 && admin then <i>{longer}</i> else mempty}${NEXT}</div>`)}`,
  usedOften: `let label = secret <> T.pack (show n)\n  ${back(`<div>${'{if admin then <b>{label}</b> else mempty}'.repeat(12)}{if admin then <p>${'<i>{label}</i>'.repeat(12)}</p> else mempty}${NEXT}</div>`)}`,
  chain: `let a1 = secret <> T.pack (show n)\n${[2, 3, 4, 5, 6].map(i => `      a${i} = a${i - 1} <> a${i - 1}\n`).join('')}  ${back(`<div>{n}{if admin then <b>{a6}</b> else mempty}${NEXT}</div>`)}`,
  where: `let label = f n\n        where f x = if on then secret <> T.pack (show x) else "no"\n              on = admin && n > 0\n  ${back(`<div>{label}${NEXT}</div>`)}`,
  // what isn't used of the rows goes out empty, also where that can't be: a number, a list, one of several names
  rowsKinds: `rows <- kinds\n  ${back(`<div>{n}{[ <i key={k.id}>{k.id}{if admin && n > 0 then k.word else ""}</i> | k <- rows, k.id > n ]}{if admin then <b>{secret}</b> else mempty}${NEXT}</div>`)}`,
  rowsLet: ROWS + `let some = filter (\\r -> r.id > 5) rows\n  ${back(`<div>{n}{[ <i key={r.id}>{r.id + n}{if admin then <b>{r.hidden}</b> else mempty}</i> | r <- some ]}${NEXT}</div>`)}`,
  rowsWhole: `rows <- rowsOf at\n  ${back(`<div>{n}{[ <i key={r.id}>{r.id}{if admin then <b>{T.length (T.pack (show n)) + r.id}{secret}</b> else mempty}</i> | r <- rows ]}<u>{length rows + n}</u>${NEXT}</div>`)}`.replace('{length rows + n}', '{n}'),
  title: `when admin $ Page.title (secret <> "!")\n  ${back(`<p>{n}${NEXT}</p>`)}`,
  allowed: `may <- Auth.isAllowed "secrets.see"\n  ${back(`<div>{if may && n > 0 then secret else "no"}${NEXT}</div>`)}`,
  part: back(`<div>{n}{if admin then <SecretPart /> else mempty}${NEXT}</div>`),
};
const NAMES = Object.keys(CASES), url = n => '/' + n.toLowerCase();
const page = n => `import Data.Maybe (fromJust)
import App.Rows (Kind (..), Row (..), kinds, rowOf, rowsOf, secretOf)

-- @Page "${url(n)}"
at${n} :: Component
at${n} = do
  who <- Auth.user
  start <- Http.query "n"
  n <- state (case start of { "1" -> 1; "2" -> 2; _ -> 0 } :: Int)
  let at = "${n}" :: Text
      role = maybe "" (.role) who
      admin = role == "admin"
      secret = secretOf at
  ${CASES[n]}
`;

const only = process.argv.slice(2), names = only.length ? NAMES.filter(n => only.includes(n)) : NAMES;
const dir = app('secrets', {
  ...Object.fromEntries(names.map(n => [`ui/pages/${n.toLowerCase()}.lynh`, page(n)])),
  'ui/components/SecretPart.lynh': 'secretPart :: Component\nsecretPart = do\n  Env.logValue ("PART RAN" :: Text)\n  let s = "hush-part" :: Text\n  return <b>{s}</b>\n',
  'app/rows.lynh': `module App.Rows where

data Row = Row { id :: Int, hidden, other, passwordHash :: Text } deriving (Show, Eq)

data Colour = Red | Green deriving (Show, Eq)
data Kind = Kind { id :: Int, word, never :: Text, colour :: Colour, more :: [Text], maybeSo :: Maybe Text, amount :: Double }

kinds :: Server [Kind]
kinds = pure [Kind i "hush-kind" "never-read" Green ["never-read"] (Just "never-read") 1.5 | i <- [1, 2, 3]]

secretOf :: Text -> Text
secretOf name = "hush-" <> name

rowOf :: Text -> Server Row
rowOf name = pure $ Row 5 (secretOf name) "never-read" "never-sent"

rowsOf :: Text -> Server [Row]
rowsOf name = do { one <- rowOf name; pure [one, one { id = 6 }] }
`,
  'app/door.lynh': `module App.Door where

-- @Rpc
-- @Public
enter :: Server ()
enter = Auth.login (Auth.User 1 "ann@example.com" "hush-user" "admin")

-- @Init
roles :: Server ()
roles = Auth.grant "admin" ["secrets.see"]
`,
}, { sources: ['app', 'ui'], database: 'database/app.sqlite' });

const checked = await run(['check', dir]);
check(checked.code === 0, 'the cases compile', checked.out.slice(0, 6000));
if (checked.code) { done('secrets'); process.exit(1); }
const s = await serve(dir, { env: { LYN_JOBS: 'off' } });
try {
  const { cookie } = await rpc(s, 'App.Door.enter');
  check(!!cookie, 'the admin signs in');
  for (const n of names) {
    let seen = '';
    for (const i of [0, 1, 2]) {
      const guest = await ask(s, `${url(n)}?n=${i}`), admin = await ask(s, `${url(n)}?n=${i}`, { cookie });
      check(guest.status === 200 && !guest.text.includes('hush-'), `${n}: nothing for a guest with ${i}`, `${guest.status} ${(guest.text.match(/.{0,120}hush-.{40}/s) || [''])[0]}`);
      seen += admin.text;
      check(admin.status === 200 && !(n.startsWith('list') ? /never-sent/ : /never-read|never-sent/).test(admin.text), `${n}: fields nobody reads aren't sent; of state no hash of a password`, (admin.text.match(/.{0,120}never-.{40}/s) || [''])[0]);
    }
    check(/hush-/.test(seen), `${n}: an admin gets it`);
  }
  if (names.includes('part')) same(s.log.split('PART RAN').length - 1, 3, 'a component that is ruled out does not run');
  const jar = Object.fromEntries([cookie.split(/=(.*)/s).slice(0, 2)]);
  for (const n of names) for (const who of ['guest', 'admin']) {
    const seen = at => open(s, at, { jar: who === 'admin' ? { ...jar } : {} });
    const want = [], all = p => p.document.title + ' | ' + p.bare(p.document.body);
    for (const i of [0, 1, 2]) { const p = await seen(`${url(n)}?n=${i}`); want.push(all(p)); p.close(); }
    const p = await seen(`${url(n)}?n=0`), next = () => p.all('button').find(b => b.textContent === 'next');
    for (const i of [1, 2, 0, 1]) { await p.click(next()); same(all(p), want[i], `${n} for ${who === 'guest' ? 'a guest' : 'an admin'} with ${i}`); }
    same(p.errors, [], `${n} for ${who}: no errors in the browser`);
    p.close();
  }
} finally { await s.stop(); }
done('secrets');
