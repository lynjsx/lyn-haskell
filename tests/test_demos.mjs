// The examples, opened and used like a visitor would.
import { ask, serve, open, rpc, run, example, check, same, done } from './lib.mjs';

/** An example with accounts: its tables, its server, and a way to sign in with the password of its .env */
async function withAccounts(name, host) {
  const dir = example(name), m = await run(['migrate', dir]);
  check(m.code === 0, `${name}: its tables`, m.out);
  const s = await serve(dir, { env: { DEMO_PASSWORD: 'only for this test', LYN_JOBS: 'off' } });
  s.dir = dir;
  s.as = async (who, password = 'only for this test') => (await rpc(s, 'App.Accounts.signIn', [`${who}@${host}`, password])).cookie;
  /** What a function answers, or its status */
  s.say = async (cookie, fn, ...args) => { const r = await rpc(s, fn, args, { cookie }); return r.json?.ok ? r.json.result : r.status; };
  s.jar = cookie => Object.fromEntries(cookie.split('; ').map(c => [c.slice(0, c.indexOf('=')), c.slice(c.indexOf('=') + 1)]));
  /** Nobody gets in without a sign-in, or with a wrong password */
  s.closed = async (pages, functions) => {
    for (const u of pages) { const r = await ask(s, u); check(r.status === 302 && r.headers.location === '/login', `${name}: ${u} asks for a sign-in`, [r.status, r.text.slice(0, 200)]); }
    for (const [f, ...args] of functions) same(await s.say('', f, ...args), 401, `${name}: ${f} too`);
    const wrong = await rpc(s, 'App.Accounts.signIn', [`maya@${host}`, 'admin']);
    same([wrong.status, wrong.cookie], [422, ''], `${name}: a wrong password`);
  };
  return s;
}

// A public demo: DEMO_LOGIN=on shows the password of the accounts, and only then
for (const [name, host] of [['kanban', 'kanban.example'], ['roster', 'roster.example']]) {
  const dir = example(name), env = { DEMO_PASSWORD: 'the shown word', LYN_JOBS: 'off', APP_ENV: 'production', APP_KEY: 'zq8f3nVx0LwT7pRk2HsYb5JcEu9GmDa1' };
  await run(['migrate', dir], { env });
  let s = await serve(dir, { env });
  check(!(await ask(s, '/login')).text.includes('the shown word'), `${name}: the sign-in page keeps the password for itself`);
  await s.stop();
  s = await serve(dir, { env: { ...env, DEMO_LOGIN: 'on' } });
  const p = await open(s, '/login');
  same(p.find('[type=password]').value, 'the shown word', `${name}: a public demo fills it in`);
  const other = p.all('button').filter(b => /^[A-Z][a-z]+$/.test(b.textContent) && b.textContent !== 'Join')[1];
  await p.click(other);
  same([p.find('[type=email]').value, p.find('[type=password]').value], [`${other.textContent.toLowerCase()}@${host}`, 'the shown word'], `${name}: another account at a press`);
  same(p.errors, [], `${name}: no errors on the sign-in page`);
  const r = await rpc(s, 'App.Accounts.signIn', [p.find('[type=email]').value, p.find('[type=password]').value]);
  same(r.status, 200, `${name}: and that one gets in`);
  p.close();
  await s.stop();
}

{ // ---- site ----
  const s = await serve(example('site'));
  for (const [u, status, says] of [['/', 200, 'Welcome'], ['/products', 200, 'Black tea'], ['/products?q=MUG', 200, 'Products matching MUG'], ['/products?q=%3Cb%3E', 200, 'No products match &quot;&lt;b&gt;&quot;'], ['/products/mug', 200, 'Stoneware'], ['/products/nope', 404, 'Product not found'], ['/about', 200, 'About us'], ['/nowhere', 404, 'Return home']]) {
    const r = await ask(s, u);
    check(r.status === status && r.text.includes(says), `site: ${u}`, `${r.status} ${r.text.slice(0, 200)}`);
  }
  const names = async u => [...(await ask(s, u)).text.matchAll(/<li><a [^>]*>([^<]*)/g)].map(m => m[1]);
  same([await names('/products'), await names('/products?sort=price')], [['Black tea', 'Green tea', 'Mug', 'Teapot'], ['Black tea', 'Green tea', 'Mug', 'Teapot']], 'site: by name and by price');
  const p = await open(s, '/products/mug');
  await p.click('main button');
  await p.click('main button');
  same([p.text('.cart'), p.text('main button')], ['Cart: 2', 'Add to cart (2)'], 'site: the cart in the layout follows');
  await p.click(p.all('nav button')[0]);
  await p.click(p.all('nav a')[2]);
  await p.until(() => p.find('h1')?.textContent === 'About us', 'the next page');
  same([p.text('.cart'), p.find('.site').className, p.errors], ['Cart: 2', 'site dark', []], 'site: and stays when the page changes');
  p.close();
  await s.stop();
}
{ // ---- board ----
  const s = await serve(example('board'));
  const p = await open(s, '/');
  const titles = () => p.all('.title').map(e => e.textContent);
  const press = t => p.click(p.all('.toolbar button').find(b => b.textContent === t));
  same([titles().length, p.all('.board > header .pill').map(e => e.textContent)], [4, ['3 open', '1 done']], 'board: four tasks');
  await press('Points');
  same(titles(), ['Invoice export', 'Dark mode', 'Sign-up form', 'Fix the date picker'], 'board: by points');
  await press('Title');
  same(titles(), ['Dark mode', 'Fix the date picker', 'Invoice export', 'Sign-up form'], 'board: by title');
  await p.click(p.all('.tasks input')[0]);
  same(p.all('.board > header .pill').map(e => e.textContent), ['2 open', '2 done'], 'board: one is done');
  await p.click('.toolbar input');
  same(titles(), ['Invoice export', 'Sign-up form'], 'board: without those that are done');
  await p.click(p.all('.title')[0]);
  same(p.all('.details li').map(e => e.textContent), ['Query', 'CSV writer', 'Download button', 'Tests'], 'board: the details of one');
  await p.type('.add input', 'Tea <break>');
  await p.submit('.add');
  same([titles().pop(), p.find('.add input').value], ['Tea <break>', ''], 'board: a new task');
  await p.submit('.add');
  same(titles().length, 3, 'board: not one without a name');
  same(p.errors, [], 'board: no errors');
  p.close();
  await s.stop();
}
{ // ---- kanban ----
  const s = await withAccounts('kanban', 'kanban.example');
  await s.closed(['/', '/sprints', '/team', '/insights'], [['App.Board.loadBoard'], ['App.Board.moveTask', 1, 5, 0], ['App.Board.details', 5], ['App.Board.removeTask', 1], ['App.Board.addCheck', 5, 'x'], ['App.Board.tick', 5, 1], ['App.Board.saveColumn', 0, '', '', 0], ['App.Board.dropColumn', 1], ['App.Plan.loadPlan'], ['App.Plan.putInto', 1, 1], ['App.Plan.createSprint', { name: '', goal: '', starts: '', ends: '' }], ['App.Plan.turnSprint', 1, 'completed'], ['App.Reports.myJobs'], ['App.Reports.insights'], ['App.Reports.team'], ['App.Reports.export'], ['App.Reports.digest'], ['App.Reports.shareOut']]);
  same([(await ask(s, '/tasks.csv')).status, (await ask(s, '/files/1')).status, (await ask(s, '/exports/1')).status, (await ask(s, '/tasks/1/files', { method: 'POST' })).status], [401, 401, 401, 401], 'kanban: nor a file');
  const maya = await s.as('maya'), lucas = await s.as('lucas'), rafael = await s.as('rafael');
  same([await s.say(rafael, 'App.Board.addTask', 1, 'x'), await s.say(lucas, 'App.Board.removeTask', 1), await s.say(lucas, 'App.Board.saveColumn', 3, '', '', 0), await s.say(lucas, 'App.Plan.turnSprint', 2, 'active'), await s.say(lucas, 'App.Reports.export'), await s.say(lucas, 'App.Reports.shareOut'), await s.say(rafael, 'App.Reports.insights'), await s.say(rafael, 'App.Plan.putInto', 1, 1)], Array(8).fill(403), 'kanban: who may what');
  same([await s.say(maya, 'App.Board.moveTask', 9, 1, 0), await s.say(maya, 'App.Board.moveTask', 1, 6, 0), await s.say(maya, 'App.Plan.turnSprint', 2, 'active'), await s.say(maya, 'App.Board.addTask', 1, ' ')], [404, 404, 422, 422], 'kanban: nothing of another project, one active sprint, a title');
  const p = await open(s, '/', { jar: s.jar(maya) });
  const column = i => p.all('.kanban-col')[i], codes = i => [...column(i).querySelectorAll('.task-code')].map(e => e.textContent);
  same([codes(0), codes(2), column(2).querySelector('.col-count').textContent], [['SFL-101', 'SFL-102'], ['SFL-105', 'SFL-106'], '2/3'], 'kanban: the columns');
  await p.click(column(0).querySelector('[title="One column on"]'));
  await p.idle(50);
  same([codes(0), codes(1)], [['SFL-102'], ['SFL-103', 'SFL-104', 'SFL-101']], 'kanban: a card goes on');
  const drag = (el, type) => { const e = new p.window.Event(type, { bubbles: true, cancelable: true }); e.dataTransfer = { setData() {} }; el.dispatchEvent(e); };
  drag(column(1).querySelectorAll('article')[2], 'dragstart');
  drag(column(1).querySelectorAll('article')[0], 'drop');
  await p.idle(50);
  same(codes(1), ['SFL-101', 'SFL-103', 'SFL-104'], 'kanban: dragged in front of another one');
  await p.click(column(0).querySelector('[title="Add a task"]'));
  await p.type('.quick-input', 'Tea <b>');
  await p.submit('.quick-form');
  await p.idle(50);
  same([codes(0), column(0).querySelectorAll('.card-title')[1].textContent], [['SFL-102', 'SFL-109'], 'Tea <b>'], 'kanban: a new card');
  await p.click(column(2).querySelector('article'));
  await p.idle(50);
  same(p.all('.comment-card strong').map(e => e.textContent), ['Maya Lin', 'Lucas Meyer'], 'kanban: its comments');
  const field = l => p.all('.drawer-body .field').find(e => e.firstChild.textContent === l).lastElementChild;
  same([field('Title').value, field('Priority').value, field('Points').value, field('Who').value], ['Drag cards between columns', 'urgent', '8', '4'], 'kanban: its form');
  await p.type('.new-comment input', 'Good <i>');
  await p.submit('.new-comment');
  await p.idle(50);
  same(p.all('.comment-card p').map(e => e.textContent).pop(), 'Good <i>', 'kanban: a comment');
  await p.click(p.all('.check-row input')[2]);
  await p.type('.new-check input', 'With a <pen>');
  await p.submit('.new-check');
  await p.idle(50);
  same(p.all('.check-row').map(e => [e.textContent, e.className, e.firstChild.checked]), [['Between columns', 'check-row done', true], ['Inside a column', 'check-row done', true], ['On a phone', 'check-row done', true], ['With a <pen>', 'check-row', false]], 'kanban: what is to do');
  await p.type(field('Points'), '5');
  await p.type(field('Priority'), 'low');
  await p.type(field('Labels'), ' touch,, pen ');
  await p.submit('.drawer-body form.stack');
  await p.idle(50);
  same([[...column(2).querySelectorAll('.label-chip')].map(e => e.textContent), column(2).textContent.includes('3/4 done')], [['touch', 'pen'], true], 'kanban: labels, and how far it is');
  check(!p.find('.drawer-panel') && column(2).querySelector('article').className.includes('prio-border-low') && column(2).querySelector('.pts-pill').textContent === '5' && column(2).textContent.includes('3 comments'), 'kanban: saved', column(2).outerHTML.slice(0, 900));
  await p.type('.search-input', 'lucas');
  same([codes(0), codes(2)], [[], ['SFL-105']], 'kanban: a search');
  await p.type('.search-input', '');
  const chip = t => p.all('.chip').find(c => c.textContent === t);
  await p.click(chip('urgent'));
  same([codes(1), codes(2)], [['SFL-103'], []], 'kanban: the urgent ones');
  await p.click(chip('all'));
  await p.type('.compact-select', '2');
  same([codes(0), codes(1), codes(2)], [['SFL-102'], [], []], 'kanban: those of a sprint');
  await p.type('.compact-select', '0');
  await p.click(chip('mine'));
  same([0, 1, 2, 3, 4].flatMap(codes), [], 'kanban: the own ones');
  await p.click(chip('mine'));
  await p.click(column(3).querySelector('[title="Change this column"]'));
  await p.type('.modal-card input[name=name]', 'Second look');
  await p.type('.modal-card input[name=wip]', '1');
  await p.submit('.modal-card form');
  await p.idle(50);
  same([column(3).querySelector('h2').textContent, column(3).querySelector('.col-count').textContent, p.all('.modal-card').length], ['Second look', '1/1', 0], 'kanban: another name for a column');
  await p.click(p.all('.head-actions button')[0]);
  await p.type('.modal-card input[name=name]', 'Parked');
  await p.submit('.modal-card form');
  await p.idle(50);
  same(p.all('.kanban-col h2').map(e => e.textContent).pop(), 'Parked', 'kanban: a new column');
  await p.click(p.all('.proj-item')[1]);
  await p.until(() => p.find('h1')?.textContent === 'Mobile app', 'the other project');
  same([p.all('.kanban-col').length, codes(0)], [3, ['MOB-201']], 'kanban: the other project');
  await p.click(p.all('.nav-item')[1]);
  await p.until(() => /Sprints of Mobile app/.test(p.text('main')), 'its sprints');
  same(p.errors, [], 'kanban: no errors');
  p.close();
  const lead = await s.as('maya'), other = await s.as('jordan'), last = (await s.say(lead, 'App.Board.loadBoard')).columns.at(-1).id;
  const refused = async (fn, ...args) => (await rpc(s, fn, args, { cookie: lead })).json.error;
  same([await refused('App.Board.dropColumn', 1), await refused('App.Board.dropColumn', 5), (await s.say(lead, 'App.Board.dropColumn', last)).columns.length, await refused('App.Board.saveColumn', 0, 'x', 'red', 1), await refused('App.Board.saveColumn', 6, 'x', '#3b82f6', 1), await refused('App.Board.saveColumn', 1, 'x', '#3b82f6', 51)],
    ['Only an empty column can go, and not the last one.', 'Only an empty column can go, and not the last one.', 5, 'Choose one of the colours.', 'This column is gone, or there are twelve already.', '0 to 50, please; 0 is no limit.'], 'kanban: columns');
  // ---- files
  const send = (cookie, id, name, type, data) => ask(s, `/tasks/${id}/files`, { method: 'POST', cookie, headers: { 'Content-Type': 'multipart/form-data; boundary=xx', Origin: s.base }, body: `--xx\r\nContent-Disposition: form-data; name="file"; filename="${name}"\r\nContent-Type: ${type}\r\n\r\n${data}\r\n--xx--\r\n` });
  const up = await send(lucas, 5, 'plan.txt', 'text/plain', 'three steps');
  same([up.status, up.headers.location, (await send(rafael, 5, 'a.txt', 'text/plain', 'x')).status, (await send(lucas, 9, 'a.txt', 'text/plain', 'x')).status, (await send(lucas, 5, 'a.html', 'text/html', '<script>1</script>')).status, (await send(lucas, 5, 'a.txt', 'text/plain', '')).status], [302, '/?task=5', 403, 404, 422, 422], 'kanban: an upload');
  const at = await ask(s, '/files/1', { cookie: rafael }), got = await ask(s, at.headers.location);
  same([at.status, got.status, got.text, (await ask(s, '/files/2', { cookie: lucas })).status], [302, 200, 'three steps', 404], 'kanban: and back');
  const t = await open(s, '/?task=5', { jar: s.jar(lucas) });
  same([t.text('.drawer-head h2'), t.all('.att-item').map(e => e.firstChild.textContent), t.errors], ['SFL-105', ['plan.txt'], []], 'kanban: a task has an address');
  t.close();
  // ---- sprints
  const g = await open(s, '/sprints', { jar: s.jar(lead) });
  g.window.confirm = () => true;
  same([g.all('.sprint').map(e => e.querySelectorAll('.sprint-row').length), g.all('.later .task-code').map(e => e.textContent)], [[6, 1], ['SFL-101', 'SFL-109']], 'kanban: the plan');
  await g.click(g.all('.later .sprint-row')[1].querySelector('button'));
  await g.click(g.all('.head-actions button')[1]);
  for (const [k, v] of [['name', 'Sprint 9'], ['goal', 'Rest'], ['ends', '2031-01-02']]) await g.type(`#sprint input[name=${k}]`, v);
  await g.submit('#sprint');
  await g.idle(50);
  same([g.all('.sprint').map(e => e.querySelectorAll('.sprint-row').length), g.all('.later .task-code').map(e => e.textContent)], [[7, 0, 1], ['SFL-101']], 'kanban: a new sprint, and a task in the active one');
  same([await refused('App.Plan.createSprint', { name: 'x', goal: '', starts: '2031-01-02', ends: '2031-01-02' }), await refused('App.Plan.createSprint', { name: 'x', goal: '', starts: 'soon', ends: 'later' }), await refused('App.Plan.turnSprint', 1, 'planned'), await refused('App.Plan.putInto', 1, 99)], ['A sprint ends after it starts.', 'A sprint ends after it starts.', 'A sprint is planned, then active, then completed.', 'This sprint is over.'], 'kanban: what is no sprint');
  // ---- jobs: the queue is off in this server, "queue:work" does them
  await s.say(lead, 'App.Reports.shareOut');
  await s.say(lead, 'App.Reports.export');
  same([(await s.say(lead, 'App.Reports.digest')).map(j => [j.kind, j.status]), await s.say(other, 'App.Reports.myJobs')], [[['digest', 'pending'], ['export', 'pending'], ['share out', 'pending']], []], 'kanban: jobs, for who asked');
  const work = await run(['queue:work', s.dir, '--once']);
  check(work.code === 0, 'kanban: they are done', work.out);
  const jobs = await s.say(lead, 'App.Reports.myJobs'), tasks = (await s.say(lead, 'App.Board.loadBoard')).tasks;
  same([jobs.map(j => [j.status, j.progress]), jobs[1].result, jobs[0].result, /^SFL-104 for .+, SFL-109 for .+$/.test(jobs[2].result), tasks.filter(x => x.sprintId === 1 && !x.who).length], [[['completed', 100], ['completed', 100], ['completed', 100]], '9 tasks', 'Sent to 3 people', true, 0], 'kanban: what came of them');
  const file = await ask(s, `/exports/${jobs[1].id}`, { cookie: lead });
  same([file.status, file.text.split('\r\n').length, file.text.includes('"Tea <b>"'), (await ask(s, `/exports/${jobs[1].id}`, { cookie: other })).status, (await ask(s, `/exports/${jobs[0].id}`, { cookie: lead })).status], [200, 10, true, 404, 404], 'kanban: the export is for who asked');
  const n = await open(s, '/insights', { jar: s.jar(lead) });
  same([n.all('.job-box').length, n.text('.mail-preview').includes('SFL-106 Two people move one card, due '), n.all('.activity-row').length > 5, n.all('.job-box a').length, n.errors], [3, true, true, 1, []], 'kanban: insights');
  // The component that every language's Kanban has: a server function, and an if that follows its answer
  const press = t => n.click(n.all('button').find(b => b.textContent.trim() === t));
  await press('More');
  await press('Check the size');
  await n.until(() => n.text('main').includes('Fits in one sprint') && !n.text('main').includes('Task size:'), 'the answer in place of the form');
  await press('Change');
  for (let i = 0; i < 6; i++) await press('More');
  await press('Check the size');
  await n.until(() => n.text('main').includes('Split this task'), 'another answer for 8 points');
  same(n.errors, [], 'kanban: the size of a task');
  n.close();
  await g.click(g.all('.sprint')[0].querySelector('.row-between button'));
  await g.idle(50);
  same([g.all('.sprint').map(e => [e.querySelector('.pill').textContent, e.querySelectorAll('.sprint-row').length]), g.errors], [[['completed', 1], ['planned', 6], ['planned', 1]], []], 'kanban: the end of a sprint, and what goes on');
  g.close();
  same([await s.say(lead, 'App.Board.removeTask', 5).then(b => b.tasks.some(x => x.id === 5)), (await ask(s, '/files/1', { cookie: lead })).status], [false, 404], 'kanban: a task goes with its files');
  const csv = await ask(s, '/tasks.csv', { cookie: lucas });
  check(csv.status === 200 && csv.text.includes('SFL-103') && !csv.text.includes('MOB-'), 'kanban: CSV', csv.text.slice(0, 300));
  const r = await open(s, '/', { jar: s.jar(rafael) });
  same([r.all('.move-btn, .icon-btn').length, r.errors], [0, []], 'kanban: who only watches has no buttons');
  r.close();
  await s.stop();
}
{ // ---- roster ----
  const s = await withAccounts('roster', 'roster.example');
  await s.closed(['/', '/leave', '/swaps', '/people', '/wages'], [['App.Roster.week'], ['App.Roster.check', {}], ['App.Roster.copy'], ['App.Swaps.list'], ['App.Swaps.ask', 1, 4, ''], ['App.Swaps.answer', 1, true], ['App.Swaps.decide', 1, true], ['App.People.list'], ['App.People.save', {}], ['App.People.leave', 4], ['App.People.back', 4, 'x'], ['App.Pay.week'], ['App.Pay.setBudget', 1, 1], ['App.Pay.jobs'], ['App.Pay.fill'], ['App.Pay.export'], ['App.Roster.save', {}], ['App.Roster.claim', 1], ['App.Roster.decide', 1, true]]);
  const maya = await s.as('maya'), sam = await s.as('sam'), tom = await s.as('tom');
  const week = await s.say(maya, 'App.Roster.week'), his = await s.say(sam, 'App.Roster.week'), day = i => week.days[i].day;
  check(week.cost > 0 && his.cost === null && !JSON.stringify(his).includes('wage') && !(await ask(s, '/', { cookie: sam })).text.includes('kpi-label">Wages'), 'roster: wages are for the manager only', his);
  same([week.shifts.filter(x => !x.published).length, his.shifts.filter(x => !x.published).length, week.people.find(u => u.name === 'Tom Berg').hours], [2, 0, 37.5], 'roster: and so are drafts');
  same([await s.say(sam, 'App.Roster.save', {}), await s.say(sam, 'App.Roster.decide', 2, true), await s.say(sam, 'App.Roster.publish'), await s.say(sam, 'App.Roster.copy'), await s.say(sam, 'App.Swaps.decide', 1, true), await s.say(sam, 'App.People.save', {}), await s.say(sam, 'App.People.leave', 2), await s.say(sam, 'App.Pay.week'), await s.say(sam, 'App.Pay.export'), (await ask(s, '/wages', { cookie: sam })).status, (await ask(s, '/week.csv', { cookie: sam })).status, (await ask(s, '/_lyn/admin/api/call', { method: 'POST', cookie: sam, body: '{"fn":"App.Pay.people","args":[]}', headers: { 'X-Lyn-Admin': '1', 'Content-Type': 'application/json', 'X-Forwarded-For': '203.0.113.9' } })).status], Array(12).fill(403), 'roster: what staff may not');
  const shift = o => ({ id: 0, userId: 2, departmentId: 1, day: day(0), starts: '16:00', ends: '18:00', rest: 0, published: false, notes: '', ...o });
  const why = async o => (await rpc(s, 'App.Roster.save', [shift(o)], { cookie: maya })).json.error;
  same([await why({ starts: '14:00' }), await why({ userId: 5, day: day(1) }), await why({ day: '2026-02-31' }), await why({ starts: '25:00' }), await why({ departmentId: 9 }), await why({ starts: '14:30', ends: '02:00' })],
    ['This person has a shift at that time.', 'This person is on leave that day.', 'This needs a day and two times.', 'This needs a day and two times.', 'Which department?', 'This person has a shift at that time.'], 'roster: what stands against a shift');
  const free = his.shifts.filter(x => !x.userId).map(x => x.id);
  same([await s.say(tom, 'App.Roster.claim', free[0]), (await s.say(sam, 'App.Roster.claim', free[0])).shifts.find(x => x.id === free[0]).userId, await s.say(sam, 'App.Roster.claim', free[0])], [403, 4, 404], 'roster: a free shift, in one\'s own department, once');
  const p = await open(s, '/', { jar: s.jar(maya) });
  const row = n => p.all('tbody tr').find(e => e.textContent.includes(n)), cells = n => [...row(n).querySelectorAll('.shift-cell')].map(e => e.querySelectorAll('.shift-pill').length + (e.querySelector('.off-pill') ? 'L' : ''));
  same([cells('Tom'), cells('Lea')], [['1', '1', '1', '1', '1', '0', '0'], ['0L', '0L', '0L', '0', '0', '0', '0']], 'roster: the week');
  await p.click(row('Lea').querySelectorAll('.cell-add')[4]);
  await p.type('input[type=time]', '10:00');
  await p.idle(50);
  same(p.all('[role=status]').length, 0, 'roster: nothing against it');
  await p.type('.modal-card select', '4');
  await p.type('.modal-card input[type=time]', '10:01');
  await p.idle(50);
  const says = p.text('[role=status]');
  await p.type('.modal-card select', '5');
  await p.type('.modal-card input[type=time]', '10:00');
  await p.idle(50);
  same([says, p.all('[role=status]').length], ['That makes 34 of 32 hours.', 0], 'roster: what stands against it is said while one writes');
  await p.submit('.modal-card form');
  await p.idle(50);
  same(p.all('.coverage-row .text-warn').length > 3, true, 'roster: who is missing');
  same([cells('Lea')[4], p.find('.modal-card'), row('Lea').textContent.includes('10:00-17:00 draft')], ['1', null, true], 'roster: a new shift');
  await p.click(p.all('.head-actions button')[2]);
  await p.idle(50);
  same(p.all('.shift-draft').length, 0, 'roster: published');
  await p.click(p.all('.chip')[2]);
  same(p.all('tbody tr').map(e => e.querySelector('strong').textContent), ['Free shifts', 'Who is missing', 'Lea Novak', 'Sam Okoye'], 'roster: one department');
  await p.click(p.all('.week-nav button')[1]);
  await p.idle(50);
  same([p.text('.week-title').slice(8), p.all('.shift-pill').length], [(await s.say(maya, 'App.Roster.week')).days[0].day, 0], 'roster: the next week');
  await p.click(p.all('.head-actions button')[0]);
  await p.idle(50);
  await p.click(p.all('.chip')[0]);
  same([p.all('.shift-pill').length, p.all('.shift-draft').length, (await rpc(s, 'App.Roster.copy', [], { cookie: s.cookie || Object.entries(p.jar).map(x => x.join('=')).join('; ') })).json.error], [14, 13, 'There are shifts in this week already.'], 'roster: a copy of the week before, as drafts');
  same(p.errors, [], 'roster: no errors');
  p.close();
  const l = await open(s, '/leave', { jar: s.jar(tom) });
  await l.type(l.all('input[type=date]')[0], '2099-05-01');
  await l.type(l.all('input[type=date]')[1], '2099-05-03');
  await l.submit('form');
  await l.idle(50);
  same([l.all('.req-card strong').map(e => e.textContent), l.all('.req-card button').length, l.errors], [['Tom Berg'], 0, []], 'roster: a request, and only one\'s own');
  l.close();
  const all = await s.say(maya, 'App.Roster.requests');
  same([all.length, (await s.say(maya, 'App.Roster.decide', all.find(r => r.name === 'Tom Berg').id, true)).find(r => r.name === 'Tom Berg').status, (await s.say(tom, 'App.Roster.requests'))[0].decidedBy], [3, 'granted', 'Maya Lin'], 'roster: the manager decides');
  const nora = await s.as('nora'), no = async (c, fn, ...args) => (await rpc(s, fn, args, { cookie: c })).json.error;
  const own = (await s.say(maya, 'App.Roster.ask', '2099-06-01', '2099-06-02', 'other', '')).find(r => r.name === 'Maya Lin');
  same([own.kind, await no(maya, 'App.Roster.decide', own.id, true), (await s.say(nora, 'App.Roster.decide', own.id, false)).find(r => r.id === own.id).status, await no(tom, 'App.Roster.ask', '2099-06-02', '2099-06-01', 'sick', ''), await no(tom, 'App.Roster.ask', '2099-06-01', '2099-06-02', 'x', '')], ['other', 'Not your own leave. Ask a colleague.', 'refused', 'From which day to which, from today on?', 'What kind of leave?'], 'roster: nobody decides about the own leave');
  // ---- swaps: a shift of tomorrow, whatever day it is
  const soon = (0, new Date(Date.now() + 864e5 * 2).toISOString().slice(0, 10));
  const put = o => s.say(maya, 'App.Roster.save', { id: 0, userId: 4, departmentId: 2, day: soon, starts: '21:00', ends: '22:00', rest: 0, published: true, notes: '', ...o });
  await put({}); await put({ userId: 5, starts: '23:00', ends: '23:30' });
  const mine = (await s.say(sam, 'App.Swaps.list')).shifts.find(x => x.starts === '21:00'), lea = await s.as('lea'), hers = (await s.say(lea, 'App.Swaps.list')).shifts.find(x => x.starts === '23:00');
  same([await no(sam, 'App.Swaps.ask', hers.id, 5, ''), await no(sam, 'App.Swaps.ask', mine.id, 2, ''), await no(sam, 'App.Swaps.ask', mine.id, 4, '')], ["This isn't a shift of yours that is still to come.", 'Which colleague of this department?', 'Which colleague of this department?'], 'roster: what cannot be given away');
  const w = await open(s, `/swaps?shift=${mine.id}`, { jar: s.jar(sam) });
  await w.type('select[name=to]', '5');
  await w.type('#swap input', 'A concert');
  await w.submit('#swap');
  await w.idle(50);
  same([w.all('.req-card strong').map(e => e.textContent), w.text('.req-reason'), w.all('.req-card button').length, w.errors], [['Sam Okoye to Lea Novak'], 'A concert', 0, []], 'roster: a swap is asked for');
  w.close();
  const id = (await s.say(lea, 'App.Swaps.list')).swaps[0].id;
  same([await no(sam, 'App.Swaps.answer', id, true), await no(maya, 'App.Swaps.decide', id, true), (await s.say(tom, 'App.Swaps.list')).swaps, (await s.say(lea, 'App.Swaps.answer', id, true)).swaps[0].status], ['Nobody asks you for this.', "This is decided already, or the colleague hasn't said yes.", [], 'agreed'], 'roster: first the colleague');
  const o = await open(s, '/swaps', { jar: s.jar(maya) });
  await o.click('.req-card button');
  await o.idle(50);
  same([o.text('.req-card .pill'), (await s.say(lea, 'App.Swaps.list')).shifts.some(x => x.id === mine.id), (await s.say(sam, 'App.Swaps.list')).shifts.some(x => x.id === mine.id), o.errors], ['done', true, false, []], 'roster: then a manager');
  o.close();
  // ---- people
  const seen = await s.say(sam, 'App.People.list'), page = await ask(s, '/people', { cookie: sam });
  same([seen.length, seen.every(u => u.wage === null && u.email === null && u.maxHours === null), page.text.includes('@roster.example'), page.text.includes('wage_cents')], [6, true, false, false], 'roster: people without their wages');
  const e = await open(s, '/people', { jar: s.jar(maya) });
  await e.click('.page-head button');
  for (const [k, v] of [['name', 'Ada Lund'], ['email', 'Ada@roster.example'], ['wage', '20.55'], ['password', 'only for this test']]) await e.type(`.modal-card input[name=${k}]`, v);
  await e.submit('.modal-card form');
  await e.idle(50);
  await e.type('.search-input', 'ada');
  same([e.all('.staff-card').length, e.text('.staff-card .staff-stats'), e.errors], [1, '20.55 an hour 40 h a week', []], 'roster: somebody new');
  e.close();
  const ada = await s.as('ada'), person = (await s.say(maya, 'App.People.list')).find(u => u.name === 'Ada Lund'), boss = (await s.say(maya, 'App.People.list')).find(u => u.name === 'Maya Lin');
  same([(await s.say(ada, 'App.Roster.week')).cost, await no(maya, 'App.People.save', { ...boss, wage: 99 }), await no(maya, 'App.People.save', { ...person, email: 'sam@roster.example' }), await no(maya, 'App.People.save', { ...person, wage: 1001 }), await no(maya, 'App.People.save', { ...person, id: 0, email: 'b@c.d', password: 'short' }), await no(maya, 'App.People.leave', 1)],
    [null, 'Not your own wage or role. Ask a colleague.', 'This address is taken.', 'A wage up to 1000 an hour, and 1 to 60 hours a week.', 'The password needs 10 characters or more.', 'Not yourself.'], 'roster: what a manager may not');
  await put({ userId: person.id, departmentId: 1, starts: '20:00', ends: '20:30' });
  await s.say(maya, 'App.People.leave', person.id);
  same([await s.say(ada, 'App.Roster.week'), await s.as('ada'), (await s.say(maya, 'App.Roster.week')).people.length, await no(maya, 'App.Roster.save', shift({ userId: person.id, day: soon })), (await s.say(maya, 'App.People.back', person.id, 'another password')).find(u => u.id === person.id).active, (await s.as('ada', 'another password')) !== ''], [401, '', 6, "This person doesn't work here any more.", true, true], 'roster: who has left is out at once');
  // ---- wages, and jobs
  const wages = await s.say(maya, 'App.Pay.week');
  same([wages.departments.map(d => d.budget), (await s.say(maya, 'App.Roster.week')).cost, await no(maya, 'App.Pay.setBudget', 1, -1), (await s.say(maya, 'App.Pay.setBudget', 1, 10.5)).departments[0].budget], [[420000, 90000], wages.departments.reduce((n, d) => n + d.cost, 0), 'An amount from 0 to 1,000,000, please.', 1050], 'roster: wages');
  await put({ userId: 0, starts: '05:00', ends: '06:00' });
  const later = await s.as('maya'), there = async () => (await s.say(later, 'App.Roster.week')).shifts.find(x => x.starts === '05:00');
  if (!await there()) await s.say(later, 'App.Roster.turn', 1);
  await s.say(later, 'App.Pay.fill');
  await s.say(later, 'App.Pay.export');
  const work = await run(['queue:work', s.dir, '--once']);
  const jobs = await s.say(later, 'App.Pay.jobs');
  same([work.code, jobs.map(j => [j.kind, j.status, j.progress]), /free shifts have somebody/.test(jobs[1].result), [4, 5].includes((await there()).userId), await s.say(nora, 'App.Pay.jobs')], [0, [['wages', 'completed', 100], ['fill', 'completed', 100]], true, true, []], 'roster: free shifts find somebody');
  const file = await ask(s, `/wages/${jobs[0].id}`, { cookie: later });
  same([file.status, file.text.split('\r\n')[0], file.text.includes('"Sam Okoye"') || file.text.includes('"Lea Novak"'), (await ask(s, `/wages/${jobs[0].id}`, { cookie: nora })).status, (await ask(s, `/wages/${jobs[1].id}`, { cookie: later })).status], [200, 'name,department,hours,over,wage,pay', true, 404, 404], 'roster: the export is for who asked');
  for (const u of ['/', '/leave', '/swaps', '/people', '/wages']) for (const [n, c] of Object.entries({ later, sam })) {
    if ((await ask(s, u, { cookie: c })).status === 403) continue;
    const x = await open(s, u, { jar: s.jar(c) });
    same([x.all('h1').length, x.errors], [1, []], `roster: ${u} for ${n}`);
    x.close();
  }
  await s.stop();
}
done('demos');
