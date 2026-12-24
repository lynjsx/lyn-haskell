// The components that lynh ui:add copies: each one compiles in a project, draws what it says, and works in the browser.
import fs from 'node:fs';
import path from 'node:path';
import { app, check, done, open, run, same, serve } from './lib.mjs';

const dir = app('kit', {
  'ui/pages/layout.lynh': 'layout :: Html -> Component\nlayout children = return <main>{children}<Toast /></main>\n',
  'ui/pages/index.lynh': `index :: Component
index = do
  toast <- context "toast" ""
  let count = 12 :: Int
      people = [["Ada", "ada@example.com"], ["Bo <b>", "bo@example.com"]] :: [[Text]]
  return
    <div>
      <Card title="Orders"><StatCard label="Today" value={count} trend="+2" /><StatCard label="Ever" value={<b>many</b>} /></Card>
      <Card>no title</Card>
      <Badge text="Paid" tone="success" /><Badge text="New" />
      <Button label="New order" href="/orders/new" />
      <FormField name="email" label="Email" kind="email" value="a@b" problem="No address" />
      <FormField name="name" label="Name" value="" />
      <DataTable columns={["Name", "Email"]} rows={people} />
      <Modal label="Terms" title="Terms of sale" text="Goods can be returned" />
      <Tabs items={[("Price", "12 a month"), ("Terms", "Cancel any day")]} />
      <button type="button" id="save" onClick={toast =: "Saved"}>Save</button>
    </div>
`,
});
const list = await run(['ui:list']);
const names = fs.readdirSync(new URL('../runtime/kit', import.meta.url)).map(f => path.basename(f, '.lynh')).sort();
check(list.code === 0 && names.every(n => list.out.includes(n)) && names.length === 9, 'ui:list names them', list.out);
for (const n of names) { const r = await run(['ui:add', n, dir]); check(r.code === 0 && fs.existsSync(path.join(dir, 'ui/components', `${n}.lynh`)), `ui:add ${n}`, r.out); }
check((await run(['ui:add', 'Card', dir])).code !== 0, 'ui:add leaves a file that is there');
check((await run(['ui:add', '../Card', dir])).code !== 0, 'ui:add takes names only');
const s = await serve(dir), p = await open(s, '/');
same([p.all('.card h3').map(e => e.textContent), p.all('.stat-value').map(e => e.innerHTML), p.all('.stat-trend').length], [['Orders'], ['12', '<b>many</b>'], 1], 'cards');
same([p.all('.badge').map(e => e.className), p.find('a.btn').className, p.find('a.btn').getAttribute('href')], [['badge badge-success', 'badge badge-info'], 'btn btn-primary', '/orders/new'], 'badges and a button');
same([p.all('.form-field input').map(e => [e.name, e.type, e.value, e.getAttribute('aria-invalid')]), p.all('.form-error').map(e => e.textContent)], [[['email', 'email', 'a@b', 'true'], ['name', 'text', '', 'false']], ['No address']], 'fields');
await p.type('.data-table input', 'BO <');
same(p.all('.data-table tbody td').map(e => e.textContent), ['Bo <b>', 'bo@example.com'], 'a table that is searched');
await p.click('.modal-wrap .btn');
same(p.text('.modal h3'), 'Terms of sale', 'a dialog');
await p.click('.modal .btn');
same(p.all('.modal').length, 0, 'and closed');
await p.click(p.all('[role=tab]')[1]);
same([p.all('[role=tabpanel]').map(e => e.hidden), p.all('[role=tab]').map(e => e.getAttribute('aria-selected'))], [[true, false], ['false', 'true']], 'tabs');
await p.click('#save');
same(p.text('.toast').replace(/\s+/g, ' ').trim(), 'Saved Close', 'a message from another component');
await p.click('.toast button');
same([p.all('.toast').length, p.errors], [0, []], 'which goes away');
p.close();
await s.stop();
done('kit');
