// Every view of Studio's and the Admin Console's pages, opened with what this port really answers: about an app that has
// something in every section, and about one that has nothing. tests/pages holds what opens them; all ports share it.
//   node tests/test_pages.mjs
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, TMP, app, ask, check, done, hub, rpc, run, serve, sleep } from './lib.mjs';

const COMMIT = 'a1b2c3d4'.repeat(5), LIBRARY = 'components/Feedback/StatusBadge/', REPO = 'lynjsx/haskell-components';
const RAW = `https://raw.githubusercontent.com/${REPO}/${COMMIT}/`;
const BADGE = 'statusBadge :: Text -> Component\nstatusBadge label = return <span>{label}</span>\n';
const github = hub('pages');
github.tell({
  [`https://api.github.com/repos/${REPO}/commits/main`]: [200, JSON.stringify({ sha: COMMIT })],
  [`${RAW}registry.json`]: [200, JSON.stringify({ components: [{ name: 'StatusBadge', version: '1.1.0', category: 'Feedback', author: 'Jane Dev', website: 'https://janedev.example', contributedAt: '2026-05-01', description: 'A pill', tags: ['status'],
    file: `${LIBRARY}component/StatusBadge.lynh`, demo: `${LIBRARY}demo/Demo.lynh`, docs: `${LIBRARY}docs/README.md`, faq: `${LIBRARY}faq/FAQ.md`, image: `${LIBRARY}preview.png` }] })],
  [`${RAW}${LIBRARY}component/StatusBadge.lynh`]: [200, BADGE],
  [`${RAW}${LIBRARY}demo/Demo.lynh`]: [200, 'demo :: Component\ndemo = return <StatusBadge label="Online" />\n'],
  [`${RAW}${LIBRARY}docs/README.md`]: [200, '# StatusBadge\n\nA **pill**.\n'],
  [`${RAW}${LIBRARY}faq/FAQ.md`]: [200, '## Why?\n\nBecause.\n'],
});
const dir = app('pages', {
  '.env': 'APP_NAME=Shop\nAPP_KEY=0123456789abcdef0123456789abcdef\nCACHE_DRIVER=file\nMAIL_FROM=Shop <shop@example.com>\n',
  'app/start.lynh': `module App.Start where

-- @Init
start :: Server ()
start = do
  _ <- Db.exec "CREATE TABLE IF NOT EXISTS users (id INTEGER PRIMARY KEY, name TEXT, email TEXT, role TEXT, password TEXT)" []
  n <- Db.value "SELECT COUNT(*) FROM users" [] :: Server Int
  when (n == 0) $ void $ Db.exec "INSERT INTO users VALUES (1,'Ada','ada@example.com','admin','x'), (2,'Bob','bob@example.com','editor','x'), (3,'Cy','cy@example.com','viewer','x')" []
  Auth.grant "editors" ["cards.view"]
  Page.adminGroup "Cards" "tasks" 1 "Every card"
  Live.allow "orders" "public"
  Live.allow "orders:*" "public"
`,
  'ui/pages/layout.lynh': 'layout :: Html -> Component\nlayout children = return <main>{children}</main>\n',
  'ui/pages/index.lynh': `-- @Rpc
-- @Public
-- @Admin title="Save a card" type="action" group="Cards" confirm="Sure?" danger=true
saveCard :: Text -> Int -> Server Text
saveCard title _copies = pure title

index :: Component
index = do
  cart <- context "cart" (0 :: Int)
  left <- state (1 :: Int)
  saved <- state ""
  return <section><Card title="Cart"><b>{cart}</b></Card><button onClick={do { saved =: saveCard "x" 1; left -= 1 }}>Add {left}{saved}</button></section>
`,
  'ui/components/Card.lynh': 'card :: Text -> Html -> Component\ncard title children = return <div><h2>{title}</h2>{children}</div>\n',
  'app/cards.lynh': `module App.Cards where

data Card = Card { id :: Int, title :: Text, n :: Int }
data Cards = Cards { items :: [Card] }
data Numbers = Numbers { cards :: Int, open :: Bool }
data Imported = Imported { imported :: Int }

-- @Route "GET" "/api/cards"
-- @Auth
-- @Admin title="All cards" type="table" group="Cards" columns="title, n" fields='{"status": {"label": "Status", "input": "select", "options": {"open": "Open", "done": "Done"}, "help": "Which ones", "placeholder": "any"}}'
allCards :: Server Cards
allCards = pure (Cards [Card 1 "One" 5, Card 2 "Two" 7])

-- @Admin title="Import cards" type="import" group="Cards" columns="title, n"
importCards :: [Map Text Text] -> Server Imported
importCards rows = pure (Imported (length rows))

-- @Admin title="Numbers" type="stats" group="Reports" icon="chart" groupOrder=3
numbers :: Server Numbers
numbers = pure (Numbers 2 True)

-- @Admin title="Rebuild the index" type="action" group="Maintenance"
rebuild :: Server Int
rebuild = pure 1
`,
  'app/shop.lynh': `module App.Shop where

-- @Schedule "0 3 * * *"
cleanUp :: Server ()
cleanUp = pure ()

-- @Schedule "0 0 31 2 *"
report :: Server ()
report = fail' 500 "No space left"

-- @Job "fails"
fails :: Int -> Server ()
fails _ = fail' 500 "No paper"

-- @Job "counts"
counts :: Int -> Server ()
counts _ = Queue.progress 50 "Half"

-- @Route "POST" "/api/start"
-- @Public
begin :: Server ()
begin = do
  _ <- Queue.push "fails" (1 :: Int)
  _ <- Queue.push "counts" (2 :: Int)
  _ <- Db.exec "UPDATE lyn_jobs SET max_attempts = 1" []
  Cache.set "cards.all" [1 :: Int, 2] 60
  Cache.set "cards.kept" [1 :: Int] 0

-- @Route "POST" "/api/later"
-- @Public
later :: Server ()
later = void $ Queue.push "counts" (3 :: Int)

data Order = Order { id :: Int, note :: Text }

-- @Route "POST" "/api/tell"
-- @Public
tell :: Server ()
tell = do
  Live.publish "orders" (Order 1 "</script>")
  Live.publish "job:17" ()
  void $ Mail.send "Ann <ann@example.com>" "Your order" "Hello. Choose a new password: https://shop.example/reset?token=abc"
`,
  'database/migrations/2026_01_01_000001_create_notes.sql': 'CREATE TABLE notes (id INTEGER PRIMARY KEY, body TEXT);\n-- down\nDROP TABLE notes;\n',
}, { name: 'Shop', sources: ['app', 'ui'], database: 'database/app.sqlite', auth: { table: 'users' } });

const headers = { 'X-Lyn-Studio': '1', 'X-Lyn-Admin': '1', 'Content-Type': 'application/json', 'Sec-Fetch-Site': 'same-origin' };
const READ = ['overview', 'routes', 'services', 'middlewares', 'impersonation', 'db/tables', 'migrations', 'queue', 'live', 'schedules', 'mail', 'cache', 'ui/catalog', `ui/remote?repo=${REPO}&branch=main`];
let s;
const send = async (url, body, cookie = '') => {
  const r = await ask(s, encodeURI(url), { headers: { ...headers, ...(cookie ? { Cookie: cookie } : {}) }, ...(body ? { method: 'POST', body: JSON.stringify(body) } : {}) });
  check(r.status === 200, `${url} answers`, `${r.status} ${r.text.slice(0, 300)}`);
  return r;
};
const preview = async read => { for (const f of ['component/StatusBadge.lynh', 'demo/Demo.lynh', 'docs/README.md', 'faq/FAQ.md']) await read(`ui/remote/preview?file=${LIBRARY}${f}&repo=${REPO}&branch=${COMMIT}`); };

/** Every answer the pages read, by the address they ask (without the API's prefix) */
async function answers() {
  const studio = {}, admin = {}, read = async a => { studio[a] = (await send(`/_lyn/studio/api/${a}`)).json; };
  await send('/api/start', {});
  await send('/_lyn/studio/api/queue/work', {});
  await send('/api/later', {});
  const role = (await send('/_lyn/admin/api/dev-login', { id: 1 })).cookie;
  await send('/_lyn/admin/api/rbac/permissions', { key: 'cards.print', label: 'Print cards', group: 'Cards', description: 'On paper' }, role);
  const [{ id }] = (await send('/_lyn/admin/api/rbac', undefined, role)).json.roles;
  const editors = (await send('/_lyn/admin/api/rbac/roles', { id, name: 'Editors', description: 'Who edit', permissions: ['cards.view', 'cards.print'] }, role)).json.role;
  await send('/_lyn/admin/api/rbac/groups', { name: 'Desk', description: 'The desk', roleIds: [editors.id], memberIds: ['2'] }, role);
  await send('/api/tell', {});
  for (const id of (await send('/_lyn/studio/api/schedules')).json.tasks.map(t => t.id)) await send('/_lyn/studio/api/schedules/run', { id });
  await ask(s, '/?q=1');
  await rpc(s, 'Ui.Pages.Index.saveCard', ['x', 1]);
  await ask(s, '/api/cards');
  for (const a of [...READ, 'db/rows?table=users&page=1']) await read(a);
  for (const m of studio.mail.messages) await read(`mail/message?id=${m.id}`);
  await preview(read);
  await read('profiler');
  for (const a of ['schema', 'docs', 'rbac', 'rbac/inspect?userId=2&check=cards.view']) admin[a] = (await send(`/_lyn/admin/api/${a}`, undefined, role)).json;
  // With a file that doesn't compile and one that uses a component there isn't; the server goes on with the app it has
  fs.writeFileSync(path.join(dir, 'ui/components/Broken.lynh'), 'broken :: Component\nbroken = return <div>\n');
  fs.writeFileSync(path.join(dir, 'ui/components/Lost.lynh'), 'lost :: Component\nlost = return <Missing title="x" />\n');
  for (const a of ['graph', 'diagnostics']) for (let i = 0; i < 100; i++) { const r = await ask(s, `/_lyn/studio/api/${a}`, { headers }).catch(() => null); if (r?.status === 200) { studio[a] = r.json; break; } await sleep(100); }
  check(JSON.stringify(studio.graph).includes('Missing'), 'the graph knows of the component that is missing');
  return { studio, admin };
}
async function nothing() {
  const all = { studio: {}, admin: {} }, read = async a => { all.studio[a] = (await ask(s, encodeURI(`/_lyn/studio/api/${a}`), { headers })).json; };
  for (const a of [...READ, 'graph', 'diagnostics', 'profiler']) await read(a);
  await preview(read);
  for (const t of all.studio['db/tables'].tables.filter(t => t.name !== 'lyn_sessions')) await read(`db/rows?table=${t.name}&page=1`);
  for (const a of ['schema', 'docs', 'rbac']) all.admin[a] = (await ask(s, `/_lyn/admin/api/${a}`, { headers })).json;
  return all;
}
const bare = app('pages-nothing', { 'ui/pages/index.lynh': 'index :: Component\nindex = return <p>Hello</p>\n' }, { database: 'database/app.sqlite' });
for (const [what, folder, collect, least] of [['an app with something everywhere', dir, answers, 80], ['an app with nothing', bare, nothing, 30]]) {
  s = await serve(folder, { env: { ...github.env, LYN_JOBS: 'off' } });
  const file = path.join(TMP, `${path.basename(folder)}-answers.json`);
  try { fs.writeFileSync(file, JSON.stringify(await collect())); } finally { await s.stop(); }
  const r = await run([path.join(ROOT, 'tests/pages/smoke.js'), file, path.join(ROOT, 'runtime/ui')], { bin: process.execPath, timeout: 300000 });
  const views = Number(/^(\d+) views, nothing wrong$/m.exec(r.out)?.[1]);
  check(r.code === 0 && views >= least, `${what}: every view opens, and nothing is wrong in it`, r.out.slice(0, 3000));
}
done('pages of Studio and Admin');
