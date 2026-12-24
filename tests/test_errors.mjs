// Mistakes: each is reported at its place in the .lynh file, in words for people, before or instead of what GHC says
import { app, check, done, run, same } from './lib.mjs';

const page = (state, markup, top = '') => `module Ui.Pages.Index where
${top}
-- @Page "/"
home :: Component
home = do
${state}  return
    <main>
      ${markup}
    </main>
`;
const N = '  n <- state 1\n';
const CASES = {
  unclosed: [page(N, '<b>{n}'), '10:5', /<b> of line 9 is still open/],
  wrongEnd: [page(N, '<b>{n}</i>'), '9:13', /<b> of line 9 is still open/],
  brace: [page(N, '<b>{n</b>'), '9:11', /no }/],
  unknownName: [page(N, '<b>{m}</b>'), '9:11', /not in scope.*m|m.*not in scope/i],
  unknownTag: [page(N, '<Counter />'), '9:7', /Counter/],
  changesInMarkup: [page(N, '<b>{n =: 2}</b>'), '9:', /changes in the browser/],
  boolShown: [page(N, '<b>{n > 1}</b>'), '9:', /True and False/],
  stateInLet: ['-- @Page "/"\nhome :: Component\nhome = do\n  let n = state 1\n  return <b>x</b>\n', '4:11', /line of its own/],
  types: [page('  n <- state (1 :: Int)\n', '<b>{T.length n}</b>'), '9:', /Text/],
  serverInBrowser: [page(N + '  s <- state ""\n', '<button onClick={s =: secret}>x</button>\n      <i>{s}{n}</i>', '\nsecret :: Text\nsecret = unsafePerformIO (readFile "/etc/hosts") `seq` "x"\n').replace('module', 'module').replace('where\n', 'where\nimport System.IO.Unsafe\n'), ':', /server/],
  rpcOpen: [page(N, '<b>{n}</b>', '\n-- @Rpc\nsave :: Int -> Server Int\nsave n = pure n\n'), '4:', /@Public|@Auth/],
  unknownProp: [page(N, '<Tag colour="x" />', '\ntag :: Text -> Component\ntag label = return <b>{label}</b>\n'), '12:12', /knows no colour/],
  missingProp: [page(N, '<Tag />', '\ntag :: Text -> Component\ntag label = return <b>{label}</b>\n'), '12:7', /needs label/],
  twoPages: [page(N, '<b>{n}</b>', '\n-- @Page "/"\nother :: Component\nother = return <b>x</b>\n'), ':', /"?\/"?/],
  fetchInBranch: ['-- @Page "/"\nhome :: Component\nhome = do\n  ok <- state False\n  if ok then do\n    x <- liftIO (pure "a")\n    return <b>{x :: Text}</b>\n  else return <i onClick={ok =: True}>x</i>\n', '6:', /Fetch it before the if/],
  contextName: [page('  let k = "x"\n  n <- context k 1\n', '<b>{n}</b>'), '7:16', /written as a text/],
  function: [page(N, '<b>{(+ n)}</b>'), '9:', /still waits/],
  data: [page('  p <- state (Point 1)\n', '<b>{p}</b>', 'data Point = Point Int'), '9:', /can't show Point/],
  notPlain: [page('  p <- state (+ (1 :: Int))\n', '<b>{p 1}</b>'), '6:', /can't go between/],
  unknownType: ['-- @Page "/"\nhome :: Component\nhome = do\n  item <- Db.one "select 1" []\n  case item of\n    Just x -> return <b>{x.name}</b>\n    Nothing -> return <i>none</i>\n', '4:11', /^ui[^\n]*GHC can't tell which type Db.one gives here[^\n]*\n$/],
  noField: [page(N, '<b>{(point 1).size}{n}</b>', 'data Point = Point { left :: Int }\npoint = Point'), '10:', /Point has no field size/],
  noFieldAlone: ['-- @Page "/"\nhome :: Component\nhome = do\n  item <- Db.one "select 1" [] :: Server (Maybe Item)\n  return <b>{fmap (.colour) item}{(Item 1).size}</b>\n\ndata Item = Item { id :: Int }\n', '5:', /^ui[^\n]*has no field colour[^\n]*\n(ui[^\n]*has no field size[^\n]*\n)?$/],
  parse: ['-- @Page "/"\nhome :: Component\nhome = do\n  let x = = 1\n  return <b>x</b>\n', '4:11', /parse error/],
  noTime: [page(N, '<b>{n}</b>', '\n-- @Schedule "0 8 * * MON"\nmonday :: Server ()\nmonday = pure ()\n'), '3:', /"0 8 \* \* MON" isn't a time/],
  comment: [page(N, '<b>{-n}</b>'), '9:10', /blank before/],
};
const results = await Promise.all([0, 1].map(async k => {
  const out = [];
  for (const [i, [name, [text]]] of Object.entries(CASES).entries()) if (i % 2 === k) out.push([name, await run(['check', app(name, { 'ui/pages/index.lynh': text })])]);
  return out;
}));
for (const [name, { code, out }] of results.flat()) {
  const [, at, words] = CASES[name];
  same(code, 1, `${name}: the check fails`);
  check(out.includes(`ui/pages/index.lynh:${at === ':' ? '' : at}`), `${name}: at ${at}`, out);
  check(words.test(out), `${name}: in these words`, out);
  check(!/Lyn_|Lyn\.Internal|LYN:|HasCallStack|\.hs\b/.test(out), `${name}: nothing of the machinery`, out);
  if (process.env.SHOW) console.log(name.padEnd(18), out.trim());
}
done('errors');
