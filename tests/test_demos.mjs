// The examples, opened and used like a visitor would.
import { ask, serve, open, rpc, run, example, check, same, done } from './lib.mjs';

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
done('demos');
