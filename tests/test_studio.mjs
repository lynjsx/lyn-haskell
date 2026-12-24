// Studio and the Admin Console in this port: the pages that Studio writes work, and every sample they show compiles.
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, app, ask, check, done, open, run, same, serve, sleep } from './lib.mjs';

const dir = app('studio', {
  'app/start.lynh': `module App.Start where

-- @Init
start :: Server ()
start = do
  _ <- Db.exec "CREATE TABLE IF NOT EXISTS users (id INTEGER PRIMARY KEY, name TEXT NOT NULL, email TEXT NOT NULL, role TEXT NOT NULL DEFAULT 'member', password_hash TEXT NOT NULL DEFAULT '')" []
  _ <- Db.exec "CREATE TABLE IF NOT EXISTS teas (id INTEGER PRIMARY KEY, name TEXT NOT NULL, grams INTEGER NOT NULL, price REAL, \\"where\\" TEXT, organic BOOLEAN NOT NULL DEFAULT 0)" []
  n <- Db.value "SELECT COUNT(*) FROM users" [] :: Server Int
  when (n == 0) $ do
    hash <- Auth.hashPassword "the right one"
    _ <- Db.exec "INSERT INTO users (name, email, role, password_hash) VALUES ('Ada', 'ada@example.com', 'admin', ?)" [Db.p hash]
    forM_ [1 :: Int .. 30] $ \\i -> Db.exec "INSERT INTO teas (name, grams, price) VALUES (?, ?, 1.5)" [Db.p ("Tea " <> tshow i), Db.p i]
`,
  'app/admin/team.lynh': `module App.Admin.Team where

data NewMember = NewMember { name, email :: Text }

-- @Auth "admin"
-- @Admin group="Team" type="import" title="Import" columns="name,email"
importMembers :: [NewMember] -> Bool -> Server Int
importMembers rows dryRun = do
  unless dryRun $ forM_ rows $ \\m -> Db.insert "INSERT INTO users (name, email) VALUES (?, ?)" [Db.p m.name, Db.p m.email]
  pure (length rows)

-- @Auth "admin"
-- @Rpc
deleteMember :: Int -> Server Int
deleteMember i = Db.exec "DELETE FROM users WHERE id = ? AND role <> 'admin'" [Db.p i]
`,
  'ui/pages/index.lynh': 'index :: Component\nindex = return <p>home</p>\n',
}, { database: 'database/app.sqlite', auth: { table: 'users' } });

const s = await serve(dir, { command: 'dev' });
const X = { 'X-Lyn-Studio': '1', 'Content-Type': 'application/json' };
const get = async a => (await ask(s, `/_lyn/studio/api/${a}`, { headers: X })).json;
const post = (a, body) => ask(s, `/_lyn/studio/api/${a}`, { method: 'POST', headers: X, body: JSON.stringify(body) });
const until = async (url, what) => { for (let i = 0; i < 200; i++) { await sleep(100); const r = await ask(s, url).catch(() => null); if (r?.status === 200) return r; } check(false, what, s.log.slice(-900)); return { text: '' }; };

const o = await get('overview');
same([o.framework.id, o.framework.lang, o.framework.fileExt, o.framework.componentsRepo], ['lyn-haskell', 'haskell', '.lynh', 'lynjsx/haskell-components'], 'the name of the port');
for (const u of ['/_lyn/studio', '/_lyn/admin']) { const r = await ask(s, u); check(r.status === 200 && r.text.includes('<'), u); }

// ---- a page for a table that is there
const crud = await post('ui/crud', { model: 'teas' });
same([crud.status, crud.json.path, crud.json.component, crud.json.route], [200, 'ui/pages/teas.lynh', 'Teas', '/teas'], 'a page for a table');
await until('/teas', 'the page compiles');
const p = await open(s, '/teas');
const names = () => p.all('tbody tr').map(e => e.children[1].textContent), field = n => p.find(`form [name=${n}]`);
same([p.text('h1'), names().length, names()[0], p.text('.pager').replace(/\s+/g, ' ').trim()], ['Teas (30)', 25, 'Tea 30', 'Page 1 of 2 Next'], 'the newest rows');
await p.type(field('name'), 'Tea <b>');
await p.type(field('grams'), '9007199254740993');
await p.type(field('price'), '2.25');
await p.click(field('organic'));
await p.submit('.crud-form');
await p.idle(80);
same([p.all('tbody tr')[0].textContent, field('name').value, field('organic').checked, p.errors], ['31Tea <b>90071992547409932.25yesDelete', '', false, []], 'a new row, with a number that JavaScript would round');
await p.click('tbody button');
await p.idle(80);
same([names()[0], p.text('h1')], ['Tea 30', 'Teas (30)'], 'and it goes again');
p.close();
const add = args => ask(s, '/_lyn/rpc', { method: 'POST', headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' }, body: JSON.stringify({ fn: 'Ui.Pages.Teas.teasAdd', args }) });
for (const [args, said] of [[['A', 'many', '', '', false], 'Grams has to be a whole number'], [['A', '9223372036854775808', '', '', false], 'Grams has to be a whole number'], [['A', '1', 'x', '', false], 'Price has to be a number'], [[' ', '1', '', '', false], 'Name is required']]) {
  const r = await add(args);
  check(r.status === 422 && r.text.includes(said), `the server checks what was typed: ${args}`, r.text);
}
same((await ask(s, '/teas?page=2')).text.match(/<tr data|<tr/g).length, 6, 'the second page');
same((await post('ui/crud', { model: 'teas' })).status, 409, 'not twice');

// ---- a page and a migration for a table that isn't
const made = await post('ui/crud', { model: 'OrderItem', fields: 'title:string, count:int, class:string, paid:bool, state:string', virtual: true, auth: true });
same([made.status, made.json.path], [200, 'ui/pages/order_items.lynh'], 'a page for a new model');
await until('/teas', 'the app still compiles');
for (let i = 0; i < 100 && !((await ask(s, '/order_items')).status === 401); i++) await sleep(100);
same([(await ask(s, '/order_items')).status, (await post('migrations/run', {})).status], [401, 200], 'it asks for a sign-in');
const signed = await ask(s, '/_lyn/admin/api/login', { method: 'POST', headers: { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json' }, body: '{"email":"ada@example.com","password":"the right one"}' });
const jar = Object.fromEntries(signed.cookie.split('; ').map(c => [c.slice(0, c.indexOf('=')), c.slice(c.indexOf('=') + 1)]));
const q = await open(s, '/order_items', { jar });
await q.type('[name=title]', 'A line');
await q.type('[name=class]', 'odd name');
await q.submit('.crud-form');
await q.idle(80);
same([q.all('tbody tr td').map(e => e.textContent).slice(0, 7), q.errors], [['1', 'A line', '0', 'odd name', 'no', '', 'Delete'], []], 'the new table');
q.close();

// ---- the admin console
const schema = (await ask(s, '/_lyn/admin/api/schema', { cookie: signed.cookie, headers: { 'X-Lyn-Admin': '1' } })).json;
same(schema.items.map(i => [i.title, i.group, i.type, i.danger]).sort(), [['Delete Member', 'Team', 'action', true], ['Import', 'Team', 'import', false]], 'what the console shows, partly by the names');
const rows = await ask(s, '/_lyn/admin/api/invoke', { method: 'POST', cookie: signed.cookie, headers: { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json' }, body: JSON.stringify({ id: schema.items.find(i => i.title === 'Import').id, args: { rows: [{ name: 'Bo', email: 'bo@example.com' }, { name: 'Cy', email: 'cy@example.com' }], dryRun: false } }) });
same([rows.status, rows.json?.result ?? rows.json], [200, 2], 'an import');
same((await ask(s, '/_lyn/rpc', { method: 'POST', cookie: signed.cookie, headers: { 'Content-Type': 'application/json', 'X-Lyn-Rpc': '1' }, body: '{"fn":"App.Admin.Team.importMembers","args":[[],true]}' })).status, 404, 'a page can not call it');
await s.stop();

// ---- every sample that the console shows, in a project of its own each
const plain = t => t.replace(/&lt;/g, '<').replace(/&gt;/g, '>').replace(/&quot;/g, '"').replace(/&#x27;/g, "'").replace(/&amp;/g, '&');
const samples = JSON.parse(fs.readFileSync(path.join(ROOT, 'runtime/port/admin-docs.json'), 'utf8')).sections.flatMap(x => [...x.html.matchAll(/<pre[^>]*>([^]*?)<\/pre>/g)].map(m => [x.id, plain(m[1])]));
const code = samples.filter(([, t]) => /^-- (app|ui)\//.test(t));
check(code.length === 13, 'the samples of the help', code.length);
const files = Object.fromEntries(code.map(([, t], i) => [`app/sample${i}.lynh`, t]).filter(([, t]) => !t.includes('ui/pages/board')));
files['ui/pages/board.lynh'] = '-- @NoLayout\nindex :: Component\nindex = return <TaskHeader title="x" />\n' + code.filter(([, t]) => t.includes('ui/pages/board')).map(([, t]) => t).join('\n\n');
const text = (await (async () => { const c = fs.readFileSync(path.join(ROOT, 'host/lyn_devtools.c'), 'utf8'); return key => { const at = c.indexOf(`{"${key}",`), end = c.indexOf('"},', at); return [...c.slice(at + key.length + 4, end + 1).matchAll(/"((?:[^"\\]|\\.)*)"/g)].map(m => JSON.parse(`"${m[1]}"`)).join(''); }; })());
files['app/empty.lynh'] = `data Person = Person { id :: Int, name, email :: Text }\ndata NewPerson = NewPerson { name, email, role :: Text }\n${text('emptyCode')}\n`;
files['app/group.lynh'] = `newtype Item = Item { title :: Text }\n${text('groupSnippet').replace(/\{slugIdent\}/g, 'shop').replace(/\{name\}/g, 'Shop').replace(/\{(order|nextOrder)\}/g, '3').replace(/\{\w+Json\}/g, '"Shop"')}\n`;
const sample = app('samples', files), said = await run(['check', sample]);
check(said.code === 0, 'the samples of the console compile', said.out);
for (const f of ['host/lyn_devtools.c', 'host/lyn_devtools.h', 'host/lyn_studio_ui.c', 'runtime/port/admin-docs.json']) check(!/lynroc|\bRoc\b|\w!\(|State\.use/.test(fs.readFileSync(path.join(ROOT, f), 'utf8')), `${f} speaks Haskell`);
done('studio and admin');
