{-# LANGUAGE UndecidableInstances #-}
-- | State, handlers and components, and how a component becomes HTML.
module Lyn.Server
  ( Component, Server, Handler, Html, Event, State (..)
  , state, context, live, liveFrom, readState
  , (=:), (+=), (-=), (%=), (<~), call
  , fail', invalid, require, component, now, callAs, wire, outer, Asks (..)
  , renderPage
    -- * What the compiler writes
  , stateAt, contextAt, liveAt, liveFromAt, el, txt, hole, attr, sattr, keyed, on, embed, block, bound, onAt, dyn, cap, capIf, capRows, capState
  , ToHandler (..)
  ) where

import Control.Exception (throwIO)
import Control.Monad
import Control.Monad.IO.Class
import Data.IORef
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy.Builder (Builder)
import Data.Text.Lazy.Builder qualified as B
import Lyn.Host
import Lyn.Html
import Lyn.Json
import Lyn.Wire

-- | A page or a part of one
type Component = Server Html

-- | A value that the page follows. In a component its name reads as the plain value.
data State a = State { stateName :: !Text, stateValue :: a }

infixr 2 =:, +=, -=, %=, <~

onlyInMarkup :: String -> a
onlyInMarkup what = error (what ++ " is used where the compiler of Lyn doesn't see it: it belongs into a component of a .lynh file")

-- | @quantity <- state 2@: a value that changes in the browser. The page follows it.
state :: Wire a => a -> Server (State a)
state _ = onlyInMarkup "state"
-- | @cart <- context "cart" []@: one value for the whole page, shared by all components that name it
context :: Wire a => Text -> a -> Server (State a)
context _ _ = onlyInMarkup "context"
-- | @votes <- live "votes" count@: follows what 'Lyn.Live.publish' says on this channel
live :: Wire a => Text -> a -> Server (State a)
live _ _ = onlyInMarkup "live"
-- | @orders <- liveFrom "table:orders" newest@: asks the server function again when something happens on the channel
liveFrom :: Wire a => Text -> Server a -> Server (State a)
liveFrom _ _ = onlyInMarkup "liveFrom"

readState :: State a -> a
readState = stateValue

inBrowser :: Handler a
inBrowser = Handler (ioError (userError "a handler runs in the browser"))

-- | Gives state a new value
(=:) :: State a -> a -> Handler ()
_ =: _ = inBrowser
(+=), (-=) :: Num a => State a -> a -> Handler ()
_ += _ = inBrowser
_ -= _ = inBrowser
-- | Changes state with a function: @items %= filter (/= item)@
(%=) :: State a -> (a -> a) -> Handler ()
_ %= _ = inBrowser
-- | Gives state what an action or a server function answers
(<~) :: State a -> Handler a -> Handler ()
_ <~ _ = inBrowser
-- | Calls a server function from a handler. The compiler writes it where the function stands with all its values.
call :: (Asks m, Wire a) => m a -> Handler a
call _ = inBrowser

-- | The value as it is now, also when state changes after this line. The compiler writes it for a let in a handler
now :: a -> Handler a
now _ = inBrowser
-- | What 'call' becomes: the function's name and its values. The function itself stays on the server
callAs :: (Asks m, Wire a) => m a -> String -> [Json] -> Handler a
callAs _ _ _ = inBrowser
wire :: Wire a => a -> Json
wire = toWire
-- | What a server function may be
class Monad m => Asks m where asks :: m a -> Server a
instance Asks Server where asks = id
instance Asks IO where asks = liftIO

class ToHandler h where toHandler :: h -> Event -> Handler ()
instance ToHandler (Handler a) where toHandler h _ = void h
instance (e ~ Event, ToHandler h) => ToHandler (e -> h) where toHandler f e = toHandler (f e) e

-- | Ends the page or the function with a status and a text for the visitor
fail' :: Int -> Text -> Server a
fail' s m = liftIO (throwIO (LynError s m []))
-- | 422 with a text for each field of a form
invalid :: [(Text, Text)] -> Server a
invalid fs = liftIO (throwIO (LynError 422 "Please check what you entered" fs))
-- | Goes on only when this holds
require :: Bool -> Int -> Text -> Server ()
require ok s m = unless ok (fail' s m)

-- ---------------------------------------------------------------- written by the compiler

add :: (Frame -> IORef [(Text, Json)]) -> Text -> Json -> Server ()
add which k v = Server (\f -> modifyIORef' (which f) ((k, v) :))

stateAt :: Wire a => String -> a -> Server (State a)
stateAt n v = State (T.pack n) v <$ add frameState (T.pack n) (forPage (toWire v))

contextAt :: Wire a => String -> Text -> a -> Server (State a)
contextAt n0 key v = do
  let n = T.pack n0
  j <- liftIO (ask "context" [JText key, forPage (toWire v)])
  add frameState n j
  pure (State n (either (const v) id (fromWire j)))

liveAt :: Wire a => String -> Text -> a -> Server (State a)
liveAt n channel v = do
  m <- liftIO (ask "live" [JText channel, JText ""])
  add frameLive (T.pack n) m
  stateAt n v

liveFromAt :: (Asks m, Wire a) => String -> String -> Text -> m a -> Server (State a)
liveFromAt n fn channel act = do
  m <- liftIO (ask "live" [JText channel, JText (T.pack fn)])
  add frameLive (T.pack n) m
  asks act >>= stateAt n

el :: Int -> Text -> [Attr] -> [Html] -> Html
el = HEl
txt :: Text -> Html
txt = HText
hole :: ToHtml a => a -> Html
hole = toHtml
attr :: ToAttr a => Text -> a -> Attr
attr n v = Attr n (toAttr v)
sattr :: Text -> Text -> Attr
sattr n v = Attr n (AText v)
keyed :: ToAttr a => a -> Attr
keyed = Key . toAttr
on :: ToHandler h => Text -> h -> Attr
on n h = On 0 n (dyn (toHandler h))
embed :: Server Html -> Html
embed = HAct

block :: ToHtml a => Int -> Dyn a -> Html
block n d = HBlock n d { dynValue = toHtml (dynValue d) }
bound :: ToAttr a => Int -> Text -> Dyn a -> Attr
bound n name d = Bound n name d { dynValue = toAttr (dynValue d) }
onAt :: ToHandler h => Int -> Text -> Dyn h -> Attr
onAt n name d = On n name d { dynValue = toHandler (dynValue d) }

dyn :: a -> Dyn a
dyn = Dyn []
-- | The value goes to the page as this key, and into the function
cap :: Wire a => Int -> a -> Dyn (a -> b) -> Dyn b
cap = capIf True
-- | The same, but it only goes to the page when what needs it can be shown at all
capIf :: Wire a => Bool -> Int -> a -> Dyn (a -> b) -> Dyn b
capIf may k a d = Dyn ([("k" <> T.pack (show k), forPage (toWire a)) | may] ++ dynProps d) (dynValue d a)
-- | Rows of which only these fields are used: the others go to the page empty, wherever their type has something empty
capRows :: forall a b. Wire a => Bool -> [String] -> Int -> a -> Dyn (a -> b) -> Dyn b
capRows may fields k a d = Dyn ([("k" <> T.pack (show k), forPage (foldl without rows (nub (names rows)))) | may] ++ dynProps d) (dynValue d a)
  where
    rows = toWire a
    names = \case { JList xs -> concat [ [ f | (f, _) <- fs, T.unpack f `notElem` fields ] | JObject fs <- xs ]; _ -> [] }
    without j f = head ([ j' | e <- [empty, const JNull], let j' = change f e j, Right _ <- [fromWire j' :: Either Text a] ] ++ [j])
    change f e = \case { JList xs -> JList [ case x of { JObject fs -> JObject [ (g, if g == f then e v else v) | (g, v) <- fs ]; _ -> x } | x <- xs ]; j -> j }
    empty = \case { JText _ -> JText ""; JInt _ -> JInt 0; JNum _ -> JNum 0; JBool _ -> JBool False; JList _ -> JList []; JObject fs -> JObject [ (g, empty v) | (g, v) <- fs ]; JNull -> JNull }
-- | The hash of a password never goes to a page
forPage :: Json -> Json
forPage = \case
  JObject fs -> JObject [ (f, case v of { JText _ | f `elem` ["passwordHash", "password_hash"] -> JText ""; _ -> forPage v }) | (f, v) <- fs ]
  JList xs -> JList (map forPage xs)
  j -> j
capState :: Wire a => String -> State a -> Dyn (State a -> b) -> Dyn b
capState _ s d = Dyn (dynProps d) (dynValue d s)

component :: String -> Bool -> Bool -> Server Html -> Server Html
component name guarded stateful act = pure (HRun (T.pack name) guarded stateful act)
outer :: Html -> Html
outer = HOuter

-- ---------------------------------------------------------------- HTML

renderPage :: Server Html -> IO Builder
renderPage act = do
  f <- newFrame ""
  runServer act f >>= html (Ctx f False Nothing Nothing)

data Ctx = Ctx { frame :: Frame, inBlock :: Bool, chosen :: Maybe (IORef (Maybe Text)), around :: Maybe Ctx }

newFrame :: Text -> IO Frame
newFrame n = Frame n <$> newIORef [] <*> newIORef [] <*> newIORef [] <*> newIORef 0

flat :: Html -> [Html]
flat = \case { HNone -> []; HMany hs -> concatMap flat hs; h -> [h] }

html :: Ctx -> Html -> IO Builder
html c = \case
  HNone -> pure mempty
  HText t -> pure (B.fromText (escape t))
  HRaw t | c.inBlock -> pure ("<lyn-html style=\"display:contents\" data-pe-html=\"\">" <> B.fromText t <> "</lyn-html>") -- as the browser draws it
         | otherwise -> pure (B.fromText t)
  HMany hs -> mconcat <$> mapM (html c) hs
  HAct act -> runServer act c.frame >>= html c
  HKey _ h -> html c h
  HOuter h -> html (maybe c (\o -> o { chosen = c.chosen }) c.around) h
  HBlock n d
    | c.inBlock -> html c (dynValue d)
    | otherwise -> do
        note c.frame (dynProps d)
        inner <- html c { inBlock = True } (dynValue d)
        let m = B.fromText (T.pack (show n))
        pure ("<!--pe:b:" <> m <> "-->" <> inner <> "<!--/pe:b:" <> m <> "-->")
  HRun name guarded stateful act -> do
    may <- if guarded then ask "guard" [JText name] else pure (JBool True)
    if may == JBool False then pure mempty else island c stateful name act
  HEl n tag attrs kids -> uncurry (<>) <$> pieces c n tag attrs kids

note :: Frame -> [(Text, Json)] -> IO ()
note f ps = do
  modifyIORef' (frameLives f) (+ 1)
  modifyIORef' (frameProps f) (reverse ps ++)

-- | A component with its state, and with its number in the page when something of it changes in the browser. In a part
-- that the browser draws, only its state stands at it.
island :: Ctx -> Bool -> Text -> Server Html -> IO Builder
island o stateful name act = do
  f <- newFrame name
  top <- flat <$> (runServer act f >>= settle f)
  before <- readIORef (frameLives (frame o))
  let c = Ctx f o.inBlock Nothing (Just o)
      one = case top of { [HEl n tag as ks] -> Just (n, tag, as, ks); _ -> Nothing }
  body <- case one of -- its inside first: that says whether it has anything for the browser
    Just (n, tag, as, ks) -> pieces c n tag as ks
    Nothing -> do { b <- mconcat <$> mapM (html c) top; pure (mempty, b) }
  after <- readIORef (frameLives (frame o))
  lives <- readIORef (frameLives f)
  number <- if lives > 0 && not o.inBlock then ask "island" [JText name] else pure JNull
  st <- reverse <$> readIORef (frameState f)
  case number of
    JText i -> do
      when (after > before) $ fail' 500 (name <> " has state or handlers of its own, and got something between its tags that changes in the browser too. Give it plain markup, or move the state out of one of the two") `runServer` f
      ps <- reverse <$> readIORef (frameProps f)
      lv <- reverse <$> readIORef (frameLive f)
      let pay = JObject ([("state", JObject st), ("props", JObject (once ps))] ++ [("live", JObject lv) | not (null lv)])
          at = B.fromText (" data-pe-id=\"" <> i <> "\" data-pe-comp=\"" <> escape name <> "\"")
          script = "<script type=\"application/json\" data-pe-state=\"" <> B.fromText i <> "\">" <> B.fromText (encodeForScript pay) <> "</script>"
      pure (wrap one body at <> script)
    _ | o.inBlock && stateful -> pure (wrap one body (B.fromText (" data-pe-s=\"" <> escape (encodeText (JObject st)) <> "\"")))
      | otherwise -> pure (fst body <> snd body)
  where
    wrap one body at = case one of
      Just _ -> fst body <> at <> snd body
      Nothing -> "<div" <> at <> " style=\"display:contents\">" <> snd body <> "</div>"
    once = foldr (\(k, v) l -> (k, v) : filter ((/= k) . fst) l) []
    settle f h = case flat h of -- a component that is nothing but another one, or a do that ended early
      [HAct a] -> runServer a f >>= settle f
      hs -> pure (HMany hs)

-- | "<b class=..." and ">...</b>": the number of an island goes between them
pieces :: Ctx -> Int -> Text -> [Attr] -> [Html] -> IO (Builder, Builder)
pieces c n tag attrs kids = do
  let given = [(name, v) | a <- attrs, Just (name, v) <- [plain a]]
      plain = \case { Attr k v -> Just (k, v); Bound _ k d -> Just (k, dynValue d); _ -> Nothing }
      moving = [dynProps d | Bound _ _ d <- attrs] ++ [dynProps d | On _ _ d <- attrs]
      marked = not c.inBlock && not (null moving)
      value = lookup "value" given
      low = T.toLower tag
      own = case (low, value) of { ("textarea", Just _) -> True; ("select", Just _) -> True; _ -> False }
  when marked (note c.frame (concat moving))
  isChosen <- case (low, c.chosen) of
    ("option", Just ref) -> readIORef ref >>= \case
      Just want | want == maybe (T.strip (plainText kids)) valueText value -> True <$ writeIORef ref Nothing
      _ -> pure False
    _ -> pure False
  let start = "<" <> B.fromText tag
        <> mconcat [B.fromText (renderAttr k v) | (k, v) <- given, k /= "html", not (own && k == "value")]
        <> (if any ((== "html") . fst) given then " data-pe-html=\"\"" else mempty)
        <> (if isChosen && all ((/= "selected") . fst) given then " selected" else mempty)
        <> (if marked then " data-pe-e=\"" <> B.fromText (T.pack (show n)) <> "\"" else mempty)
  if isVoid low then pure (start, ">") else do
    inner <- case (low, value, lookup "html" given) of
      (_, _, Just raw) -> pure (B.fromText (valueText raw))
      ("textarea", Just v, _) -> let t = valueText v in pure ((if "\n" `T.isPrefixOf` t then "\n" else mempty) <> B.fromText (escape t))
      ("select", Just v, _) -> do { ref <- newIORef (Just (valueText v)); mconcat <$> mapM (html c { chosen = Just ref }) kids }
      _ -> mconcat <$> mapM (html c) kids
    pure (start, ">" <> inner <> "</" <> B.fromText tag <> ">")

plainText :: [Html] -> Text
plainText = T.concat . map go
  where go = \case { HText t -> t; HMany hs -> plainText hs; HBlock _ d -> go (dynValue d); HOuter h -> go h; HKey _ h -> go h; HEl _ _ _ ks -> plainText ks; _ -> "" }
