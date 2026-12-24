// The language server: what is wrong while typing, completion, hover and definition, as an editor asks for them.
import { spawn } from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import { LYNH, ROOT, TMP, app, check, done, same, sleep } from './lib.mjs';

function server(env = {}) {
  const p = spawn(LYNH, ['lsp'], { env: { ...process.env, ...env }, stdio: ['pipe', 'pipe', 'pipe'] });
  let buf = Buffer.alloc(0), log = '', id = 0;
  const waiting = new Map(), answers = new Map();
  p.stderr.on('data', d => log += d);
  p.stdout.on('data', d => {
    buf = Buffer.concat([buf, d]);
    for (;;) {
      const h = buf.indexOf('\r\n\r\n');
      if (h < 0) return;
      const n = Number(/Content-Length: (\d+)/i.exec(buf.subarray(0, h).toString())[1]);
      if (buf.length < h + 4 + n) return;
      const m = JSON.parse(buf.subarray(h + 4, h + 4 + n).toString());
      buf = buf.subarray(h + 4 + n);
      if (m.method === 'textDocument/publishDiagnostics') { const w = waiting.get(m.params.uri); waiting.delete(m.params.uri); w?.(m.params.diagnostics); }
      else { answers.get(m.id)?.(m); answers.delete(m.id); }
    }
  });
  const send = m => { const s = JSON.stringify({ jsonrpc: '2.0', ...m }); p.stdin.write(`Content-Length: ${Buffer.byteLength(s)}\r\n\r\n${s}`); };
  const within = (map, key) => new Promise(r => { map.set(key, r); setTimeout(() => { if (map.get(key) === r) { map.delete(key); r(null); } }, 60000).unref(); });
  const uriOf = f => 'file://' + f.split('/').map(encodeURIComponent).join('/');
  let version = 1;
  const s = {
    get log() { return log; },
    ask(method, params = {}) { const n = ++id, got = within(answers, n); send({ id: n, method, params }); return got; },
    tell(method, params = {}) { send({ method, params }); },
    open(file, text) { const uri = uriOf(file), got = within(waiting, uri); s.tell('textDocument/didOpen', { textDocument: { uri, languageId: 'lynh', version: 1, text } }); return got; },
    change(file, text) { const uri = uriOf(file), got = within(waiting, uri); s.tell('textDocument/didChange', { textDocument: { uri, version: ++version }, contentChanges: [{ text }] }); return got; },
    close(file) { const uri = uriOf(file), got = within(waiting, uri); s.tell('textDocument/didClose', { textDocument: { uri } }); return got; },
    /** at: the text before the cursor, as it stands in the file */
    async at(what, file, text, at) { const i = text.indexOf(at) + at.length, before = text.slice(0, i).split('\n'); return (await s.ask(`textDocument/${what}`, { textDocument: { uri: uriOf(file) }, position: { line: before.length - 1, character: before.at(-1).length } }))?.result; },
    async stop() { await s.ask('shutdown'); s.tell('exit'); return new Promise(r => { p.on('close', r); setTimeout(() => { p.kill(); r('killed'); }, 5000).unref(); }); },
    kill() { return new Promise(r => { p.on('close', r); p.kill('SIGTERM'); }); },
  };
  s.ask('initialize');
  return s;
}
const lines = d => d === null ? 'no answer' : d.map(x => `${x.range.start.line + 1}: ${x.message}`);

const PAGE = line => `import App.Maths

-- | Shows a number
index :: Component
index = do
  n <- state (twice 2)
${line}
  return <p onClick={n =: bump n}>{n} {k} <TeaCard name="x" tea={Tea { title = "Oolong", grams = 5 }} /></p>
`;
const CLEAN = PAGE('  let k = twice 3'), BAD = PAGE('  let k = twice nosuchvar');
const MATHS = `data Tea = Tea { title :: Text, grams :: Int }

twice :: Int -> Int
twice n = n * 2

-- | One more, on the server
-- @Rpc
-- @Public
bump :: Int -> Server Int
bump n = pure (n + 1)

teaCard :: Text -> Tea -> Component
teaCard name tea = do
  let size = tea.grams
  return <b>{name} {tea.title} {size}</b>
`;
const dir = app('lsp é x', { 'ui/pages/index.lynh': CLEAN, 'app/maths.lynh': MATHS });
const index = path.join(dir, 'ui/pages/index.lynh'), maths = path.join(dir, 'app/maths.lynh');
const own = path.join(TMP, 'lsp-tmp');
fs.rmSync(own, { recursive: true, force: true });
fs.mkdirSync(own, { recursive: true });

const s = server({ TMPDIR: own });
same(lines(await s.open(index, CLEAN)), [], 'a clean page, with names of another file');
const bad = await s.change(index, BAD);
check(bad?.length === 1 && /nosuchvar/.test(bad[0].message) && bad[0].source === 'ghc' && bad[0].severity === 1, 'a name that is not there', lines(bad));
same(bad?.[0]?.range, { start: { line: 6, character: 16 }, end: { line: 6, character: 25 } }, 'at the word');
const t0 = Date.now();
const type = await s.change(index, PAGE('  let k = twice "x"'));
check(type?.length === 1 && type[0].range.start.line === 6, 'a text where a number belongs', lines(type));
check(Date.now() - t0 < 4000, 'within a moment', Date.now() - t0);
const tag = await s.change(index, CLEAN.replace('<TeaCard', '<TeaCad'));
check(tag?.length === 1 && /TeaCard/.test(tag[0].message) && tag[0].source === 'lyn' && tag[0].range.start.line === 7, "what Lyn finds itself", lines(tag));
const wide = PAGE('  let k = T.length "h\u00e9 \u{1F642}" + nosuchvar');
same((await s.change(index, wide))?.[0]?.range, { start: { line: 6, character: 29 }, end: { line: 6, character: 38 } }, 'places are in UTF-16');
const crlf = await s.change(index, BAD.replace(/\n/g, '\r\n'));
same(crlf?.map(x => x.range), bad?.map(x => x.range), 'Windows line endings');
const server2 = await s.change(index, CLEAN.replace('n =: bump n', '_ <- Db.exec "DELETE FROM x" []'));
check(server2?.length >= 1, 'server work in a handler', lines(server2));
same(lines(await s.change(index, CLEAN)), [], 'fixed: the errors go');

// what is open in the editor counts, not what is on the disk
const more = MATHS + '\nthrice :: Int -> Int\nthrice n = n * 3\n';
same(lines(await s.open(maths, more)), [], 'another file, changed in the editor');
same(lines(await s.change(index, PAGE('  let k = thrice 3'))), [], 'its new function is known before it is saved');
s.close(maths);
await sleep(500);
const gone = await s.change(index, PAGE('  let k = thrice 3'));
check(gone?.some(x => /thrice/.test(x.message)), 'and not any more when it is closed unsaved', lines(gone));
for (let i = 0; i < 6; i++) s.change(index, i % 2 ? CLEAN : BAD);
const last = await s.change(index, PAGE('  let k = other'));
check(last?.length === 1 && /other/.test(last[0].message), 'after quick changes the last text is what counts', lines(last));
await s.change(index, CLEAN);

const far = await s.change(index, CLEAN.replace('import App.Maths', ''));
check(/Tea is in app\/maths.lynh. Import it: import App.Maths$/.test(far?.[0]?.message), 'an import that is missing', lines(far));
await s.change(index, CLEAN);

// ---- hover
const said = async (file, text, at) => (await s.at('hover', file, text, at))?.contents?.value ?? null;
check(/index :: Component[^]*Shows a number/.test(await said(index, CLEAN, '\nind')), 'hover: the function itself', await said(index, CLEAN, '\nind'));
check(/twice :: Int -> Int/.test(await said(index, CLEAN, '(twi')), 'a function of another file');
check(/bump :: Int -> Server Int[^]*One more, on the server[^]*@Rpc/.test(await said(index, CLEAN, '=: bu')), 'with what is said about it');
check(/n :: State Int/.test(await said(index, CLEAN, '  n')), 'a state and its type', await said(index, CLEAN, '  n'));
check(/k :: Int/.test(await said(index, CLEAN, '{n} {k')), 'a local name and its type', await said(index, CLEAN, '{n} {k'));
check(/state :: /.test(await said(index, CLEAN, '<- sta')), 'a name of Lyn', await said(index, CLEAN, '<- sta'));
check(/teaCard :: Text -> Tea -> Component/.test(await said(index, CLEAN, '<TeaC')), 'a component where it is used');
same(await said(index, CLEAN, '\n  return '), null, 'nothing on nothing');

// ---- definition
const def = async at => { const r = await s.at('definition', index, CLEAN, at); return r && [decodeURIComponent(r.uri).slice(7 + dir.length), r.range.start.line + 1, r.range.start.character]; };
same([await def('(twi'), await def('<TeaC'), await def('{Te'), await def('=: bump n'), await def('{n} {k')], [['/app/maths.lynh', 3, 0], ['/app/maths.lynh', 12, 0], ['/app/maths.lynh', 1, 0], ['/ui/pages/index.lynh', 6, 2], ['/ui/pages/index.lynh', 7, 6]], 'definition');
check(/lib\/Lyn/.test(decodeURIComponent((await s.at('definition', index, CLEAN, '<- sta'))?.uri ?? '')), 'and into Lyn itself');

// ---- completion, also in a text that can't be read yet
const offers = async (line, at) => { const t = PAGE(line); s.change(index, t); const r = await s.at('completion', index, t, at); return r?.map(x => x.label) ?? []; };
const has = async (line, at, want, not, what) => { const o = await offers(line, at); check(want.every(w => o.includes(w)) && not.every(w => !o.includes(w)), what, o.slice(0, 30)); };
await has('  let k = tw', '= tw', ['twice'], ['bump', 'state'], 'completion: a function of the project');
await has('  rows <- Db.', 'Db.', ['query', 'exec', 'one'], ['twice', 'hashPassword'], 'the functions of Db');
await has('  who <- Auth.is', 'Auth.is', ['isAllowed', 'isDev'], ['user'], 'and only what fits');
await has('  -- @Ra', '-- @Ra', ['RateLimit'], ['Rpc'], 'annotations');
await has('  let k = <Tea', '= <Tea', ['TeaCard'], ['twice'], 'components');
await has('  let k = <TeaCard ', '= <TeaCard ', ['name', 'tea'], ['onClick', 'twice'], 'what a component takes');
await has('  let k = <button on', '= <button on', ['onClick', 'onInput'], ['twice'], 'handlers');
await has('  let k = tea.', 'tea.', ['title', 'grams'], ['twice'], 'the fields of a record');
s.change(maths, MATHS);
const syms = await s.ask('textDocument/documentSymbol', { textDocument: { uri: 'file://' + maths.split('/').map(encodeURIComponent).join('/') } });
same(syms?.result?.map(x => x.name), ['twice', 'bump', 'teaCard'], 'what a file holds');

// ---- other messages, and the end
same((await s.ask('workspace/noSuchRequest'))?.error?.code, -32601, 'a request it does not know');
s.tell('$/someNotification');
check(!fs.existsSync(path.join(dir, '.lyn-cache')), 'the project is not touched', fs.readdirSync(dir));
same(fs.readdirSync(own).filter(f => f.startsWith('lynh-lsp')).length, 1, 'it works in a folder of its own');
same([await s.stop(), fs.readdirSync(own).filter(f => f.startsWith('lynh-lsp'))], [0, []], 'which goes when it ends');

const k = server({ TMPDIR: own });
check((await k.open(index, BAD))?.length === 1, 'another one');
for (const page of ['examples/kanban/ui/pages/planning.lynh', 'examples/site/ui/pages/index.lynh', 'runtime/new/default/ui/pages/index.lynh']) same(lines(await k.open(path.join(ROOT, page), fs.readFileSync(path.join(ROOT, page), 'utf8'))), [], page);
const alone = path.join(TMP, 'lsp-alone', ...'abcdefghijklmnopq'.split(''), 'page.lynh');
fs.mkdirSync(path.dirname(alone), { recursive: true });
same(lines(await k.open(alone, 'page :: Component\npage = return <p>hi</p>\n')), [], 'a file in no project');
check((await k.change(alone, 'page :: Component\npage = return <p>hi</div>\n'))?.[0]?.range.start.line === 1, 'and what is wrong in it');
await k.kill();
same(fs.readdirSync(own).filter(f => f.startsWith('lynh-lsp')), [], 'the folder goes also when an editor stops it');

// without GHC it goes on with what Lyn finds, and says so once
const none = server({ TMPDIR: own, LYNH_GHC_LIBDIR: path.join(TMP, 'no-ghc-here') });
same(lines(await none.open(index, BAD)), [], 'no GHC: nothing of it');
check((await none.change(index, CLEAN.replace('<TeaCard', '<TeaCad')))?.length === 1, 'what Lyn finds, still');
await none.stop();
same((none.log.match(/GHC can't be started/g) || []).length, 1, 'said once', none.log);
fs.rmSync(own, { recursive: true, force: true });
fs.rmSync(path.join(TMP, 'lsp-alone'), { recursive: true, force: true });
done('language server');
