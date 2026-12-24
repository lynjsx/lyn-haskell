// The server: what fails, fails for one request only; many at once; the database, sessions, permissions, jobs, endpoints
import { app, ask, check, done, rpc, run, same, serve, sleep } from './lib.mjs';

const dir = app('server', {
  'database/migrations/001_start.sql': `CREATE TABLE notes (id INTEGER PRIMARY KEY, item_name TEXT NOT NULL UNIQUE, price REAL, done INTEGER NOT NULL DEFAULT 0, tag TEXT);
CREATE TABLE users (id INTEGER PRIMARY KEY, email TEXT UNIQUE, name TEXT, role TEXT, password TEXT);
`,
  'app/notes.lynh': `module App.Notes where

data Note = Note { id :: Int, itemName :: Text, price :: Maybe Double, done :: Bool, tag :: Maybe Text } deriving (Show, Eq)

allNotes :: Server [Note]
allNotes = Db.query "select * from notes order by id" []

addNote :: Text -> Maybe Double -> Server Int
addNote name price = Db.insert "insert into notes (item_name, price) values (?, ?)" [Db.p name, Db.p price]
`,
  'app/work.lynh': `module App.Work where

import App.Notes
import Control.Concurrent (threadDelay)

data Answer = Answer { ok :: Bool, count :: Int } deriving Show

-- @Rpc
-- @Public
crash :: Text -> Server Int
crash how = case how of
  "error" -> error "a secret detail"
  "head" -> pure (head [])
  "div" -> pure (1 \`div\` 0)
  "loop" -> let go n = if n < 0 then n else go (abs (n + 1)) in pure (go (0 :: Int))
  "library" -> pure (length (cycle [1 :: Int]))
  "memory" -> pure (sum (reverse [1 .. 2000000000]))
  "wait" -> liftIO (threadDelay 60000000) >> pure 1
  "io" -> liftIO (readFile "/nowhere/at-all") >>= pure . length
  "fail" -> fail' 409 "Not now"
  "sql" -> Db.value "select nothing from nowhere" []
  "stack" -> pure (foldr (+) 0 [1 .. 50000000])
  _ -> pure 7

-- @Rpc
-- @Public
slow :: Int -> Server Int
slow ms = liftIO (threadDelay (ms * 1000)) >> pure ms

-- @Route "GET" "/api/notes"
-- @Public
listNotes :: Server [Note]
listNotes = allNotes

-- @Route "POST" "/api/notes/{tag}"
-- @Public
postNote :: Server Answer
postNote = do
  tag <- Http.param "tag"
  new <- Http.body
  let n = new :: Note
  _ <- Db.exec "insert into notes (item_name, price, tag) values (?, ?, ?)" [Db.p n.itemName, Db.p n.price, Db.p tag]
  count <- Db.value "select count(*) from notes" []
  Http.setStatus 201
  pure Answer { ok = True, count }

-- @Rpc
-- @Public
both :: Bool -> Server Int
both good = do
  _ <- Db.transaction $ do
    _ <- addNote "first" (Just 1.5)
    unless good $ fail' 422 "The second one is wrong"
    addNote "second" Nothing
  Db.value "select count(*) from notes" []

-- One transaction in another one is a part of it
-- @Rpc
-- @Public
parts :: Server Int
parts = Db.transaction $ do
  _ <- Db.transaction (addNote "one part" Nothing)
  _ <- Db.transaction (addNote "another part" Nothing)
  n <- Db.value "select count(*) from notes" []
  when ((n :: Int) == 4) $ fail' 422 "Both were there, and go"
  pure n

-- @Rpc
-- @Public
twice :: Server Text
twice = Db.tryExec "insert into notes (item_name) values ('x')" [] >> Db.tryExec "insert into notes (item_name) values ('x')" [] >>= \\case
  Left _ -> pure "taken"
  Right _ -> pure "new"

-- @Rpc
-- @Public
signIn :: Text -> Text -> Server Bool
signIn email password = do
  u <- Db.one "select * from users where email = ?" [Db.p email]
  case u of
    Just x -> do
      good <- Auth.verifyPassword password (x :: Person).password
      when good $ Auth.login Auth.User { id = x.id, email = x.email, name = x.name, role = x.role }
      pure good
    Nothing -> pure False

data Person = Person { id :: Int, email, name, role, password :: Text } deriving Show

-- @Rpc
-- @Auth
whoAmI :: Server Text
whoAmI = maybe "nobody" (.name) <$> Auth.user

-- @Rpc
-- @Permission "notes.delete"
deleteAll :: Server Int
deleteAll = Db.exec "delete from notes" []

-- @Init
start :: Server ()
start = do
  Auth.grant "boss" ["notes.delete"]
  n <- Db.value "select count(*) from users" []
  when (n == (0 :: Int)) $ do
    h <- Auth.hashPassword "correct horse"
    forM_ [("ada@example.com", "Ada", "boss"), ("bo@example.com", "Bo", "user")] $ \\(e, name, r) ->
      Db.exec "insert into users (email, name, role, password) values (?, ?, ?, ?)" [Db.p (e :: Text), Db.p (name :: Text), Db.p (r :: Text), Db.p h]

-- @Rpc
-- @Public
later :: Text -> Server Int
later x = Queue.push "note" x

-- @Job "note"
writeLater :: Text -> Server ()
writeLater x = void (addNote x Nothing)

-- @Rpc
-- @Public
status :: Int -> Server (Maybe Queue.Status)
status = Queue.get
`,
  'ui/pages/notes/[id].lynh': `import App.Notes

-- @Page "/notes/{id}"
note :: Int -> Component
note id = do
  found <- Db.one "select * from notes where id = ?" [Db.p id] :: Server (Maybe Note)
  case found of
    Nothing -> fail' 404 "There is no such note"
    Just n -> do
      Page.title (n.itemName <> " - notes")
      return <main><h1>{n.itemName}</h1>{if n.done then <i>done</i> else mempty}<b>{n.price}</b></main>
`,
  'ui/pages/broken.lynh': `-- @Page "/broken"
broken :: Component
broken = return <p>{tshow (1 \`div\` (0 :: Int))}</p>
`,
  'ui/pages/hidden.lynh': `-- @Page "/hidden"
-- @Auth "boss"
hidden :: Component
hidden = return <p>for the boss</p>
`,
}, { database: "database/app.sqlite" });
same((await run(['migrate', dir])).code, 0, 'the migrations run');
const s = await serve(dir, { env: { APP_KEY: "x".repeat(40), LYN_MAX_SECONDS: "3" } });
const W = 'App.Work.';
let r = await rpc(s, W + 'crash', ['none']);
same([r.status, r.json?.result ?? r.json], [200, 7], 'a function answers');
for (const [how, status] of [['error', 500], ['head', 500], ['div', 500], ['io', 500], ['fail', 409], ['sql', 500]]) same((await rpc(s, W + 'crash', [how])).status, status, `crash ${how}`);
const since = Date.now();
const [loop, wait, memory, ...quick] = await Promise.all([rpc(s, W + 'crash', ['loop']), rpc(s, W + 'crash', ['wait']), rpc(s, W + 'crash', ['memory']), ...[1, 2, 3, 4].map(() => rpc(s, W + 'slow', [300]))]);
check(loop.status >= 500, 'an endless loop ends with a status', loop.status);
check(wait.status >= 500, 'waiting for ever ends too', wait.status);
check(memory.status >= 500, 'and what takes all memory', memory.status);
same(quick.map(x => x.status), [200, 200, 200, 200], 'others are answered in the meantime');
check((await rpc(s, W + 'crash', ['library'])).status >= 500, 'a loop inside a library, which GHC can not interrupt');
if (process.env.SHOW) console.log(Date.now() - since, 'ms', loop.status, wait.status, memory.status, loop.text.slice(0, 200), s.log);
same((await rpc(s, W + 'crash', ['none'])).status, 200, 'the server goes on');
r = await ask(s, '/broken');
same(r.status, 500, 'a page that fails is a 500');
same((await ask(s, '/nowhere')).status, 404, 'a page that is not there');

same((await rpc(s, W + 'both', [false])).status, 422, 'a transaction that ends early');
same((await rpc(s, W + 'both', [true])).json.result, 2, 'left nothing behind');
r = await rpc(s, W + 'parts');
same([r.status, r.json.error, (await rpc(s, W + 'parts')).status], [422, 'Both were there, and go', 422], 'transactions in a transaction end with it');
same((await rpc(s, W + 'twice')).json.result, 'taken', 'what the database refuses can be looked at');
r = await ask(s, '/api/notes');
same(r.json[0], { id: 1, itemName: 'first', price: 1.5, done: false, tag: null }, 'rows are records');
r = await ask(s, '/api/notes/red', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: JSON.stringify({ id: 0, itemName: 'posted', price: null, done: false }) });
same([r.status, r.json], [201, { ok: true, count: 4 }], 'an endpoint with a body');
r = await ask(s, '/api/notes/red', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body: '{"id":"x"}' });
same(r.status, 422, 'a body of another shape');
r = await ask(s, '/notes/1');
check(r.status === 200 && r.text.includes('<h1>first</h1>') && r.text.includes('<title>first - notes</title>') && r.text.includes('<b>1.5</b>'), 'a page with a value from its address', r.text.slice(0, 300));
same([(await ask(s, '/notes/99')).status, (await ask(s, '/notes/abc')).status], [404, 404], 'and without one');

same((await rpc(s, W + 'whoAmI')).status, 401, 'signed in only');
same((await rpc(s, W + 'signIn', ['ada@example.com', 'wrong'])).json.result, false, 'a wrong password');
const ada = await rpc(s, W + 'signIn', ['ada@example.com', 'correct horse']);
const bo = await rpc(s, W + 'signIn', ['bo@example.com', 'correct horse']);
same([ada.json.result, (await rpc(s, W + 'whoAmI', [], { cookie: ada.cookie })).json.result], [true, 'Ada'], 'signing in');
same((await rpc(s, W + 'deleteAll', [], { cookie: bo.cookie })).status, 403, 'without the permission');
same([(await ask(s, '/hidden', { cookie: bo.cookie })).status, (await ask(s, '/hidden', { cookie: ada.cookie })).status], [403, 200], 'a page for a role');
same((await rpc(s, W + 'deleteAll', [], { cookie: ada.cookie })).status, 200, 'with it');

const job = (await rpc(s, W + 'later', ['by a job'])).json.result;
for (let i = 0; i < 100 && (await ask(s, '/api/notes')).json.length === 0; i++) await sleep(100);
same((await ask(s, '/api/notes')).json.map(n => n.itemName), ['by a job'], 'a job has run');
same((await rpc(s, W + 'status', [job])).json.result.status, 'completed', 'and says so');
r = await rpc(s, W + 'slow', ['x']);
same(r.status, 422, 'a value of the wrong type');
same((await rpc(s, 'App.Notes.addNote', ['x', 1])).status, 404, 'what has no @Rpc can not be called');
await s.stop();
done('server');
