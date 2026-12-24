// The guides. Every sample of Haskell names its file in its first line; a guide's samples together are an app, which is
// checked and served, and every page of it is opened. After that, what the guide says about them is tried.
import fs from 'node:fs';
import path from 'node:path';
import { ROOT, app, ask, check, done, open, rpc, run, same, serve, sleep } from './lib.mjs';

const only = process.argv[2];
const read = f => fs.readFileSync(path.join(ROOT, f), 'utf8');
const TEXTS = ['README.md', 'SECURITY.md', 'llms.txt', 'host/CHANGES.md', ...fs.readdirSync(path.join(ROOT, 'docs')).filter(f => f.endsWith('.md')).map(f => `docs/${f}`)];
const GUIDES = TEXTS.filter(f => f.endsWith('.md') && (!only || path.basename(f) === `${only}.md`));
const post = (s, url, body, cookie = '') => ask(s, url, { method: 'POST', cookie, headers: { 'Content-Type': 'application/json' }, body: JSON.stringify(body) });
const page = async (s, url, f, o) => { const p = await open(s, url, o); try { await f(p); } finally { p.close(); } };

const TESTS = {
  README: s => page(s, '/', async p => {
    await p.click(p.all('button')[0]);
    same(p.text('b'), '3', 'the page follows its state');
    await p.click(p.all('button')[1]);
    await p.idle(50);
    check(p.document.body.textContent.includes('3 tickets ordered'), 'a function of the server answers');
  }),
  'getting-started': s => page(s, '/', async p => {
    const [less, more, order] = p.all('button');
    await p.click(more);
    same([p.text('b'), p.text('p')], ['3', 'Total: 75'], 'the page follows its state');
    await p.click(order);
    await p.idle(50);
    check(p.document.body.textContent.includes('Ordered: 3'), 'a function of the server answers');
    for (let i = 0; i < 3; i++) await p.click(less);
    check(less.disabled, 'a button is disabled by a condition');
  }),
  async pages(s) {
    const get = async u => { const r = await ask(s, u); return [r.status, r.headers.location, r.text]; };
    const [, , home] = await get('/?q=Tea');
    check(home.includes('/products/pot') && !home.includes('/products/mug') && home.includes('/shop.css') && /<title>Shop/.test(home), 'values behind the ?', home);
    const [st, , pot] = await get('/products/pot');
    check(st === 200 && pot.includes('34.00'), 'a part of the address', pot);
    const [gone, , why] = await get('/products/none');
    check(gone === 404 && why.includes('no such product'), "fail' gives the status", why);
    same((await get('/old-shop')).slice(0, 2), [302, '/'], 'a redirect');
    const [no, , lost] = await get('/nowhere');
    check(no === 404 && lost.includes('There is no such page') && lost.includes('<nav>'), '@NotFound in its layout', lost);
    check(!(await get('/print'))[2].includes('<nav>'), '@NoLayout');
  },
  async components(s) {
    const home = await ask(s, '/');
    check(/Hello, Ada \(3 visits\)!/.test(home.text.replace(/<!--.*?-->/g, '')) && home.text.includes('Welcome back.') && /Hello, Grace!/.test(home.text.replace(/<!--.*?-->/g, '')), 'parameters and children', home.text);
    await page(s, '/notes', async p => {
      const out = () => p.all('.counter output').map(e => e.textContent);
      same(out(), ['1 x 2 = 2', '10 x 2 = 20'], 'state starts with what is given');
      await p.click(p.all('.counter button')[1]);
      same(out(), ['1 x 2 = 2', '11 x 2 = 22'], 'each use has its own, and what is worked out follows');
      same(p.all('li').map(e => [e.className, e.textContent]), [['urgent', 'Water the plants'], ['', 'Read a book']], 'a list with a condition');
      await p.click('input[type=checkbox]');
      same(p.all('li').length, 1, 'a filter follows state');
      await p.click('input[type=checkbox]');
      await p.type('form input', ' <Milk> ');
      await p.submit('form');
      await p.idle(50);
      same([p.all('li').at(-1).textContent, p.find('form input').value], ['<Milk>', ''], 'a handler waits for the server');
      await p.submit('form');
      await p.idle(50);
      check(p.errors.some(e => e.includes('A note needs a text.')) || p.document.body.textContent.includes('A note needs a text.'), 'what the server refuses is said', p.errors);
      same(p.all('li').length, 3, 'and ends the handler');
    });
  },
  context: s => page(s, '/', async p => {
    for (const b of p.all('button')) await p.click(b);
    same(p.text('.badge'), '2 in the cart', 'one value for all');
  }),
  'browser-stdlib': s => page(s, '/', async p => {
    const texts = () => ['a', 'b', 'c'].map(id => p.text('#' + id));
    same(texts(), ['Ada has 3 letters', '0 little', 'ADA, GRACE'], 'made by the server');
    await p.click('button');
    same(texts(), ['Grace has 5 letters', '1,053 a lot', 'ADA, GRACE'], 'and by the browser');
  }),
  async endpoints(s) {
    await page(s, '/', async p => {
      await p.type('input', 'Tea <b>');
      await p.submit('form');
      await p.idle(50);
      same([p.all('li').map(e => e.textContent), p.find('input').value], [['1 x Tea <b>'], ''], 'a function of the server adds a row');
    });
    const add = args => rpc(s, 'Ui.Pages.Index.addItem', args);
    same([(await add(['x', 0])).status, (await add(['x', 'one'])).status, (await add(['x', 1.5])).status, (await add([' ', 1])).json.error], [422, 422, 422, 'The name has 1 to 100 characters.'], 'and refuses');
    same([(await ask(s, '/api/items/1')).json, (await ask(s, '/api/items/9')).status], [{ id: 1, name: 'Tea <b>', count: 1 }, 404], 'a route');
    same((await post(s, '/api/items', { name: 'x' })).status, 401, 'with a guard');
    check((await ask(s, '/items.csv')).text.includes('Tea <b>') && (await ask(s, '/feed.xml')).headers['content-type'].startsWith('application/xml'), 'CSV and XML');
  },
  database: s => page(s, '/', async p => {
    same(p.all('li').map(e => e.textContent), ['Ada: 50.00', 'Grace: 1.00'], 'rows as records');
    for (let i = 0; i < 6; i++) { await p.click('button'); await p.idle(30); }
    same(p.all('li').map(e => e.textContent), ['Ada: 0.00', 'Grace: 51.00'], 'a transaction happens as a whole or not at all');
    check(p.errors.some(e => e.includes("That didn't work.")), 'and says why', p.errors);
  }),
  async 'auth-and-middleware'(s, dir) {
    same([(await ask(s, '/account')).status, (await ask(s, '/account')).headers.location?.split('?')[0]], [302, '/login'], 'a guest is sent to /login');
    const hash = await run([path.join(dir, 'database/app.sqlite'), "INSERT INTO posts (user_id, title) VALUES (1, 'mine'), (2, 'not mine')"], { bin: 'sqlite3' });
    same(hash.code, 0, 'rows');
    same((await rpc(s, 'App.Accounts.signIn', ['ada@example.com', 'x'])).json.error, 'Wrong address or password.', 'a wrong password');
    same([(await rpc(s, 'App.Accounts.deletePost', [1])).status, (await rpc(s, 'App.Accounts.deleteAny', [1])).status], [401, 401], 'guards');
    const one = await rpc(s, 'App.Visits.visit'), two = await rpc(s, 'App.Visits.visit', [], { cookie: one.cookie });
    same([one.json.result, two.json.result], [1, 2], 'the session');
  },
  async 'uploads-and-storage'(s) {
    const send = (name, type, content) => ask(s, '/photos', { method: 'POST', headers: { 'Content-Type': 'multipart/form-data; boundary=b' }, body: `--b\r\nContent-Disposition: form-data; name="photo"; filename="${name}"\r\nContent-Type: ${type}\r\n\r\n${content}\r\n--b--\r\n` });
    const ok = await send('a.txt', 'text/plain', 'some words');
    same(ok.status, 200, 'an upload');
    same([(await ask(s, ok.json.address)).text, (await ask(s, ok.json.address.replace(/.$/, c => (c === '0' ? '1' : '0')))).status !== 200], ['some words', true], 'opens with its address, and with no other');
    same((await send('a.html', 'text/html', '<script>alert(1)</script>')).status, 422, 'what a browser would run is refused');
  },
  async mail(s, dir) {
    await page(s, '/', async p => {
      await p.type('textarea', 'Do you have tea?');
      await p.submit('form');
      await p.idle(80);
      check(p.document.body.textContent.includes('Thank you.'), 'sent');
    });
    check(/Question from the website[^]*Do you have tea\?/.test(fs.readFileSync(path.join(dir, '.lyn-cache/mail.log'), 'utf8')), 'it is in mail.log');
  },
  async cache(s) {
    const one = (await ask(s, '/')).text.match(/<p>(\d+)/)[1];
    await sleep(1100);
    same((await ask(s, '/')).text.match(/<p>(\d+)/)[1], one, 'kept');
    same(s.log.split('working it out').length - 1, 1, 'and worked out once', s.log);
  },
  async 'queue-and-schedule'(s, dir) {
    let job;
    await page(s, '/', async p => { await p.click('button'); await p.idle(60); job = Number(/\d+/.exec(p.text('button'))?.[0]); });
    for (let i = 0; i < 60 && (await rpc(s, 'Ui.Pages.Index.stateOf', [job])).json.result !== 'completed'; i++) await sleep(100);
    same([(await rpc(s, 'Ui.Pages.Index.stateOf', [job])).json.result, s.log.includes('Report for May')], ['completed', true], 'a job is done after the request', s.log);
    const times = await run(['schedule:list', dir]), now = await run(['schedule:run', 'Ui.Pages.Index.everyMorning', dir]);
    check(/30 8 \* \* 1-5/.test(times.out), 'schedule:list', times.out);
    check(now.code === 0 && /good morning/.test(now.out), 'schedule:run', now.out);
  },
  live: s => page(s, '/', async p => {
    await sleep(300);
    await page(s, '/', async q => { await q.click('button'); await q.idle(50); });
    for (let i = 0; i < 50 && !p.text('button').startsWith('1'); i++) await sleep(60);
    same(p.text('button'), '1 votes', 'the other page follows');
  }),
  async admin(s) {
    const items = (await ask(s, '/_lyn/admin/api/schema', { headers: { 'X-Lyn-Admin': '1' } })).json.items;
    same(items?.map(i => [i.title, i.type, i.group]).sort(), [['Mark as paid', 'form', 'Shop'], ['Orders', 'table', 'Shop']], 'the console shows them');
    same((await rpc(s, 'App.Orders.markPaid', [1])).status, 404, 'and a page can not call them');
  },
};

for (const f of GUIDES) {
  const name = path.basename(f, '.md'), samples = [...read(f).matchAll(/```(haskell|sql|json)\n([^]*?)```/g)];
  const files = {}, config = {};
  for (const [, kind, text] of samples) {
    if (kind === 'json') { try { const j = JSON.parse(text); Object.assign(config, j); } catch (e) { check(false, `${f}: JSON`, e.message); } continue; }
    const first = /^-- ([\w/.-]+\.(?:lynh|sql))\n/.exec(text);
    if (first) files[first[1]] = kind === 'sql' ? text : text.slice(first[0].length);
    else if (f === 'README.md') files['ui/pages/index.lynh'] = text;
    else check(false, `${f}: a sample without the name of its file`, text.slice(0, 80));
  }
  if (!Object.keys(files).some(x => x.endsWith('.lynh'))) continue;
  const sql = Object.keys(files).some(x => x.endsWith('.sql')) || TESTS[name]?.length > 1;
  const dir = app(name, files, { ...config, sources: ['.'], database: 'database/app.sqlite', port: undefined });
  const said = await run([sql ? 'migrate' : 'check', dir]);
  if (!check(said.code === 0, `${f}: its samples compile`, said.out)) continue;
  const s = await serve(dir);
  const urls = JSON.parse((await run(['list', dir, '--json'])).out).routes.map(p => p.path);
  for (const u of urls.filter(u => u && !u.includes('{'))) { const r = await ask(s, u); check([200, 302, 401].includes(r.status), `${f}: ${u}`, r.status + r.text.slice(0, 200)); }
  try { await TESTS[name]?.(s, dir); } catch (e) { check(false, `${f}: what it says`, e.stack); }
  await s.stop();
}

// ---- links, commands and names that the texts mention
if (!only) {
  const slug = h => h.toLowerCase().replace(/[^\p{L}\p{N}\s_-]/gu, '').trim().replace(/\s/g, '-');
  for (const f of TEXTS) {
    for (const [, to] of read(f).matchAll(/\]\(([^)\s]+)\)/g)) {
      if (/^https?:/.test(to)) continue;
      const [file, hash] = to.split('#'), at = file ? path.join(path.dirname(f), file) : f;
      const there = fs.existsSync(path.join(ROOT, at));
      check(there && (!hash || [...read(at).matchAll(/^#+ (.+)$/gm)].some(m => slug(m[1]) === hash)), `${f}: the link ${to}`);
    }
  }
  const all = TEXTS.map(read).join('\n'), help = (await run(['help'])).out;
  for (const [, c] of help.matchAll(/^ {2}lynh (\S+?)(?:,|\s)/gm)) check(all.includes(`lynh ${c.split('|')[0]}`), `the texts name lynh ${c}`);
  const lib = {};
  for (const m of fs.readdirSync(path.join(ROOT, 'lib/Lyn'))) lib[path.basename(m, '.hs')] = read(`lib/Lyn/${m}`);
  for (const [, m, n] of all.matchAll(/\b(Db|Auth|Http|Queue|Cache|Mail|Storage|Live|Crypto|Page|Env)\.([a-z]\w*)\b/g)) check(new RegExp(`^module[^]*?\\b${n}\\b[^]*?where`).test(lib[m].slice(lib[m].search(/^module/m))), `${m}.${n} is there`);
  const kit = fs.readdirSync(path.join(ROOT, 'runtime/kit')).map(x => path.basename(x, '.lynh'));
  check(kit.every(k => read('docs/ui-components.md').includes(`\`${k}\``)), 'every ready-made component is named');
  check(TEXTS.every(f => !/lynroc|\bRoc\b(?! keeps|\))/.test(read(f).replace(/Lyn Roc/g, ''))), 'no words of another port');
}
done('the guides');
