// The page of the README, from the server's HTML to a click: state, a handler, a server function, a reactive if, a list
import { app, open, serve, same, done } from './lib.mjs';

const page = `module Ui.Pages.Index where

data Item = Item { itemId :: Int, itemName :: Text } deriving (Show, Eq)

listItems :: IO [Item]
listItems = pure [Item 1 "Concert", Item 2 "Theatre"]

-- @Page "/"
tickets :: Component
tickets = do
  quantity <- state 2
  answer   <- state ""
  items    <- liftIO listItems
  let label = if quantity > 1 then "tickets" else "ticket" :: Text
  return
    <main>
      <b>{quantity}</b> {label}
      <button id="more" onClick={quantity =: quantity + 1}>more</button>
      <button id="less" onClick={quantity =: quantity - 1}>less</button>
      <input value={answer} onInput={\\e -> answer =: targetValue e} />
      <button id="order" onClick={answer =: orderTickets quantity}>Order</button>
      {if answer /= "" then <p>{answer}</p> else mempty}
      <ul>{[ <li key={itemId i}>{itemName i}</li> | i <- items ]}</ul>
    </main>

-- @Rpc
-- @Public
orderTickets :: Int -> Server Text
orderTickets n
  | n < 1 || n > 10 = fail' 422 "Between 1 and 10 tickets"
  | otherwise = pure (tshow n <> " tickets ordered")
`;
const s = await serve(app('first', { 'ui/pages/index.lynh': page }));
const p = await open(s, '/');
same(p.status, 200, 'the page answers');
same(p.text('b'), '2', 'state on the server');
same(/2 tickets/.test(p.text('main').replace(/\s+/g, ' ')), true, 'a let that follows it');
same(p.all('li').map(e => e.textContent).join(), 'Concert,Theatre', 'the list');
same(p.all('p').length, 0, 'no paragraph yet');
await p.click('#more');
same(p.text('b'), '3', 'a click');
await p.click('#less'); await p.click('#less');
same(/1 ticket(?!s)/.test(p.text('main').replace(/\s+/g, ' ')), true, 'back to one');
await p.type('input', 'hello');
same(p.text('p'), 'hello', 'typing');
await p.type('input', '');
same(p.all('p').length, 0, 'and nothing again');
await p.click('#more');
await p.click('#order'); await p.idle(50);
same(p.text('p'), '2 tickets ordered', 'the server function');
same(p.find('input').value, '2 tickets ordered', 'its answer in the field');
same(p.calls.map(c => [c.url, c.status].join()).join(), '/_lyn/rpc,200', 'one call');
same(p.errors.join('\n'), '', 'no errors');
await s.stop();
done('test_first');
