-- | The compiled app: a table of its pages and functions, which the server calls by their names (host/lyn_hs.c).
module Lyn.Run (App (..), Entry, Args, arg, param, slot, comp, fn, answer, startApp, callApp) where

import Control.Exception
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BS
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as B
import Foreign
import Foreign.C
import Lyn.Host
import Lyn.Html
import Lyn.Json
import Lyn.Server
import Lyn.Wire
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (disableAllocationLimit, enableAllocationLimit, setAllocationCounter)
import System.Timeout (timeout)

type Args = Json
type Entry = Args -> IO Json

data App = App { comps, functions :: [(Text, Entry)] }

-- | A value that a server function gets: by its place, or by its name
arg :: Wire a => Int -> Text -> Args -> a
arg i name a = case fromWire v of
  Right x | Just e <- loose v (toWire x) -> throw (LynError 422 (name <> ": " <> e) [])
          | otherwise -> x
  Left e -> throw (LynError 422 (name <> ": " <> e) [])
  where v = case a of { JList xs | x : _ <- drop i xs -> x; JObject _ | Just x <- field name a -> x; _ -> JNull }

-- | The database and forms may say a number as a text, a visitor's call may not
loose :: Json -> Json -> Maybe Text
loose given ours = case (given, ours) of
  (JText _, JInt _) -> Just "a number is needed, not a text"
  (JText _, JNum _) -> Just "a number is needed, not a text"
  (JText _, JBool _) -> Just "true or false is needed, not a text"
  (JInt _, JBool _) -> Just "true or false is needed, not a number"
  (JList a, JList b) -> firstOf (zipWith loose a b)
  (JObject a, JObject b) -> firstOf [ loose x y | (k, x) <- a, Just y <- [lookup k b] ]
  _ -> Nothing
  where firstOf l = case [ e | Just e <- l ] of { e : _ -> Just e; [] -> Nothing }

-- | A part of a page's address; what can't be read is a page that isn't there
param :: Wire a => Text -> Args -> a
param name a = case fromWire v of
  Right x -> x
  Left _ | JText _ <- v -> throw (LynError 404 "There is no such page" [])
  Left e -> throw (LynError 500 ("The page needs " <> name <> ", and its address has none: " <> e) [])
  where v = maybe JNull id (field name a)

-- | The page, in the layout: the host has it as HTML already
slot :: Args -> Html
slot a = case field "children" a of
  Just c | Just (JText t) <- field "\1html" c -> HRaw t
  _ -> HNone

comp :: (Args -> Component) -> Entry
comp f a = JText . TL.toStrict . B.toLazyText <$> renderPage (f a)

fn :: (Asks m, Wire b) => (Args -> m b) -> Entry
fn f a = toWire <$> answer (asks (f a))

answer :: Server a -> IO a
answer s = do
  r <- newIORef []
  l <- newIORef 0
  runServer s (Frame "" r r r l)

theApp :: IORef (Map (Text, Text) Entry)
theApp = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE theApp #-}

startApp :: App -> IO ()
startApp a = writeIORef theApp (Map.fromList ([(("comp", n), e) | (n, e) <- comps a] ++ [(("fn", n), e) | (n, e) <- functions a]))

-- | status: 200, 1 when the answer is complete without a value, or what went wrong. The text is malloc's.
callApp :: CString -> CString -> CString -> CSize -> CInt -> Ptr CInt -> IO CString
callApp ckind cname cjson n seconds pstatus = do
  kind <- T.decodeUtf8 <$> BS.packCString ckind
  name <- T.decodeUtf8 <$> BS.packCString cname
  json <- T.decodeUtf8With T.lenientDecode <$> BS.packCStringLen (cjson, fromIntegral n)
  app <- readIORef theApp
  setAllocationCounter most
  enableAllocationLimit
  r <- try $ timeout (fromIntegral seconds * 1000000) $ do
    entry <- maybe (throwIO (LynError 500 (name <> " isn't in this app") [])) pure (Map.lookup (if kind == "comp" then "comp" else "fn", name) app)
    args <- either (\e -> throwIO (LynError 400 e [])) pure (decode json)
    out <- entry (if kind == "job" then JList [args] else args)
    evaluate (encodeOut kind out)
  disableAllocationLimit
  case r of
    Right (Just out) -> poke pstatus 200 >> give out
    Right Nothing -> bad 500 ("This took more than " <> T.pack (show seconds) <> " seconds (LYN_MAX_SECONDS)") [] Nothing
    Left e
      | Just Finished <- fromException e -> poke pstatus 1 >> give ""
      | Just (LynError s m fs) <- fromException e -> bad s m fs Nothing
      | Just AllocationLimitExceeded <- fromException e -> bad 500 "This needs more memory than one call may take" [] Nothing
      | Just StackOverflow <- fromException e -> bad 500 "This calls itself without an end" [] Nothing
      | Just (ErrorCall m) <- fromException e -> bad 500 (T.pack m) [] Nothing
      | otherwise -> bad 500 (T.pack (case e of SomeException x -> displayException x)) [] Nothing
  where
    most = 8 * 1024 * 1024 * 1024 -- bytes that one call may ask for, one after the other
    encodeOut "comp" (JText t) = T.encodeUtf8 t
    encodeOut _ j = encode j
    give out = BS.unsafeUseAsCStringLen out $ \(p, len) -> do
      q <- mallocBytes (len + 1)
      copyBytes q p len
      pokeByteOff q len (0 :: Word8)
      pure q
    bad s m fs _ = do
      poke pstatus (fromIntegral (if s >= 400 && s <= 599 then s else 500))
      give (encode (JObject ([("message", JText (T.take 4000 m))] ++ [("fields", JObject [(k, JList [JText v]) | (k, v) <- fs]) | not (null fs)])))
