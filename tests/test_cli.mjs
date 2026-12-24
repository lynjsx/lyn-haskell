// The command: a new project of each kind, dev with changes and mistakes, build without GHC, list, make:*
import fs from 'node:fs';
import path from 'node:path';
import { LYNH, ROOT, TMP, app, ask, check, done, open, rpc, run, same, serve, sleep } from './lib.mjs';

same((await run(['version'])).out.trim(), '0.1.0', 'version');
check((await run(['help'])).out.includes('lynh new'), 'help');
same((await run(['nothing'])).code, 1, 'an unknown command');

const at = n => path.join(TMP, n);
for (const [t, ext] of [['default', 'lynh'], ['minimal', 'lhas'], ['api', 'lynh'], ['saas', 'lhas']]) {
  fs.rmSync(at(t), { recursive: true, force: true });
  const made = await run(['new', at(t), `--template=${t}`, `--ext=${ext}`]);
  same(made.code, 0, `new ${t}`);
  check(/^APP_KEY=[0-9a-f]{64}$/m.test(fs.readFileSync(path.join(at(t), '.env'), 'utf8')), `${t} has a key of its own`);
  const files = fs.readdirSync(at(t), { recursive: true }).filter(f => /\.(lynh|lhas)$/.test(f));
  check(files.length && files.every(f => f.endsWith('.' + ext)), `${t} has files that end in .${ext}`, files);
  if (t === 'saas') same((await run(['migrate', at(t)])).code, 0, 'its migrations');
  const s = await serve(at(t));
  if (t === 'default') {
    const p = await open(s, '/');
    await p.click(p.all('button')[1]); await p.click(p.all('button')[2]); await p.idle(50);
    check(p.text('main').includes('Ordered: 3 tickets') && p.text('main').includes('Total: $75'), 'the default page works', p.text('main'));
    same(p.errors, [], 'no errors'); p.close();
  } else if (t === 'minimal') {
    const p = await open(s, '/');
    await p.click('button');
    same(p.text('button'), 'Clicked 1 times', 'the minimal page works'); p.close();
  } else if (t === 'api') {
    const r = await ask(s, '/api/items', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: '{"name":"Tea","price":2.5}' });
    same([r.status, (await ask(s, '/api/items')).json], [201, [{ id: 1, name: 'Tea', price: 2.5 }]], 'the API works');
  } else {
    const jar = {}, p = await open(s, '/login', { jar });
    await p.click(p.all('button')[1]);
    await p.type('[name=name]', 'Ada'); await p.type('[name=email]', 'ada@example.com'); await p.type('[name=password]', 'short');
    await p.submit('form'); await p.idle(300);
    check(/At least 10 characters/.test(p.text('[role=alert]')), 'a short password');
    await p.type('[name=password]', 'long enough 1');
    await p.submit('form'); await p.until(() => Object.keys(jar).length, 'a session'); await p.idle(500); p.close();
    const q = await open(s, '/notes', { jar });
    await q.type('[name=body]', 'Milk'); await q.submit('form'); await q.idle(100);
    same(q.all('li').map(e => e.textContent), ['Milk'], 'an account and its notes'); q.close();
    same((await ask(s, '/notes')).status === 200, false, 'closed to others');
  }
  await s.stop();
}
same((await run(['new', at('default')])).code, 1, 'never over a folder that has files');
let r = await run(['list', at('saas')]);
check(/\/notes .*signed in/.test(r.out) && /signUp .*everybody/.test(r.out), 'list says who may use what', r.out);

// make:*
for (const [what, name] of [['page', 'about-us'], ['component', 'price-tag'], ['api', 'ping'], ['job', 'send-mail'], ['migration', 'create_items']]) same((await run([`make:${what}`, name], { cwd: at('default') })).code, 0, `make:${what}`);
fs.writeFileSync(path.join(at('default'), 'lyn.json'), fs.readFileSync(path.join(at('default'), 'lyn.json'), 'utf8').replace('["ui"]', '["ui", "api", "jobs"]'));
r = await run(['check', at('default')]);
same(r.code, 0, 'what they make compiles'); if (r.code) console.log(r.out);

// dev
const src = n => `-- @Page "/"\nhome :: Component\nhome = do\n  n <- state ${n}\n  return <main><b>{n}</b><button onClick={n += 1}>more</button></main>\n`;
const dir = app('dev', { 'ui/pages/index.lynh': src(1) });
const f = path.join(dir, 'ui/pages/index.lynh');
const s = await serve(dir, { command: 'dev' });
const until = async (re, what) => {
  const since = Date.now(); let text = '';
  while (Date.now() - since < 30000) { try { text = (await ask(s, '/')).text; if (re.test(text)) { if (process.env.SHOW) console.log(what, Date.now() - since, 'ms'); return check(true, what); } } catch { /* it starts again */ } await sleep(20); }
  return check(false, what, text.slice(0, 500));
};
await until(/<b[^>]*>.*1.*<\/b>/, 'dev serves');
fs.writeFileSync(f, src(7)); await until(/<b[^>]*>.*7.*<\/b>/, 'a change is there');
fs.writeFileSync(f, src('x')); await until(/index\.lynh.*not in scope/s, 'a mistake is on the page');
fs.writeFileSync(f, src(8)); await until(/<b[^>]*>.*8.*<\/b>/, 'and gone again');
fs.writeFileSync(path.join(dir, 'ui/pages/other.lhas'), src(5).replace('"/"', '"/other"')); fs.writeFileSync(f, src(9));
await until(/<b[^>]*>.*9.*<\/b>/, 'a new file');
same((await ask(s, '/other')).status, 200, 'is a new page');
fs.rmSync(path.join(dir, 'ui/pages/other.lhas')); fs.writeFileSync(f, src(10)); await until(/<b[^>]*>.*10.*<\/b>/, 'a file goes');
same((await ask(s, '/other')).status, 404, 'and its page too');
await s.stop();
fs.writeFileSync(f, src('x'));
const lynh = at('lynh'); // (another lynh may take the place of this one while it runs)
fs.rmSync(lynh, { force: true });
fs.linkSync(LYNH, lynh);
const t = await serve(dir, { command: 'dev', lynh, env: { LYNH_HOME: ROOT } });
check(/not in scope/.test((await ask(t, '/')).text), 'dev starts with a mistake too');
fs.rmSync(lynh);
fs.writeFileSync(f, src(3));
await (async () => { for (let i = 0; i < 1000; i++) { try { if (/<b[^>]*>.*3.*<\/b>/.test((await ask(t, '/')).text)) return check(true, 'and goes on'); } catch { /* starts */ } await sleep(20); } check(false, 'and goes on', t.log); })();
await t.stop();

// The page of an app that doesn't start always has a reason, whatever is missing: the program itself, or the words
const alone = at('alone'), bin = path.join(alone, 'app'), stamp = path.join(alone, 'stamp'), errors = path.join(alone, 'errors.json');
fs.rmSync(alone, { recursive: true, force: true });
fs.mkdirSync(alone);
fs.copyFileSync(path.join(ROOT, 'build/lyn-host'), bin);
const host = await serve(dir, { bin, project: true, cwd: alone, env: { LYN_APP_STAMP: stamp, LYN_APP_ERRORS: errors, APP_KEY: 'k'.repeat(40) } });
const reason = async () => /<pre[^>]*>([^]*?)<\/pre>/.exec((await ask(host, '/').catch(() => ({ text: '' }))).text)?.[1].replaceAll('&#39;', "'").trim();
const says = async (re, what) => { let r; for (let i = 0; i < 300 && !re.test(r = await reason()); i++) await sleep(20); check(re.test(r), what, `the page says: ${r}\n${host.log}`); };
await says(/app\.json.*can't be read/, 'no app.json');
fs.writeFileSync(errors, '[]'); fs.writeFileSync(stamp, '1');
await says(/didn't start.*errors\.json is empty/, 'mistakes without a list of them');
fs.writeFileSync(errors, '[{"code":"X","message":""}]'); fs.writeFileSync(stamp, '22');
await says(/a mistake that came without words/, 'a mistake without words');
fs.rmSync(errors); fs.rmSync(bin); fs.writeFileSync(stamp, '333');
await says(/doesn't find its own program/, 'the program is gone');
check(/the new program isn't found/.test(host.log), 'and the terminal says so', host.log);
await host.stop();

// build: runs without GHC and without the sources
r = await run(['build', at('default'), '--out', at('out')]);
same(r.code, 0, 'build'); if (r.code) console.log(r.out);
same(fs.readdirSync(at('out')).filter(x => /\.(lynh|lhas|hs|o|hi)$/.test(x)), [], 'no sources in it');
const b = await serve(at('out'), { bin: path.join(at('out'), 'app'), cwd: '/', env: { APP_KEY: 'k'.repeat(40), LYN_ENV: 'production', PATH: '/usr/bin:/bin' } });
const p = await open(b, '/');
await p.click(p.all('button')[1]);
check(p.text('main').includes('3 tickets'), 'the built app works');
check(!/\/_lyn\/studio/.test(b.log), 'without Studio');
p.close();
await b.stop();
done('cli');
