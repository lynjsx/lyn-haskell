-- | What the app asks of the server around it (host/lyn_hs.c): a name and JSON.
module Lyn.Host (ask, askFor, LynError (..), Finished (..)) where

import Control.Exception
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error qualified as T
import Foreign
import Foreign.C
import Lyn.Json
import Lyn.Wire

foreign import ccall safe "lyn_hs_host" c_host :: CString -> CString -> CSize -> Ptr CInt -> Ptr CSize -> IO CString

-- | An answer that isn't the page: a status, and what the visitor reads (below 500)
data LynError = LynError { status :: Int, message :: Text, fields :: [(Text, Text)] }
instance Show LynError where show e = T.unpack e.message
instance Exception LynError

-- | The answer is complete (a redirect, a file): nothing after it runs
data Finished = Finished deriving Show
instance Exception Finished

ask :: Text -> [Json] -> IO Json
ask op args =
  BS.useAsCString (T.encodeUtf8 op) $ \cop ->
  BS.unsafeUseAsCStringLen (encode (JList args)) $ \(p, n) ->
  alloca $ \pflag -> alloca $ \plen -> do
    poke pflag 0
    out <- mask_ $ do
      r <- c_host cop p (fromIntegral n) pflag plen
      len <- peek plen
      BS.unsafePackMallocCStringLen (r, fromIntegral len)
    flag <- peek pflag
    let text = T.decodeUtf8With T.lenientDecode out
    case flag of
      0 -> either (\e -> throwIO (LynError 500 ("The server's answer to " <> op <> " can't be read: " <> e) [])) pure (decode text)
      1 -> throwIO Finished
      _ -> throwIO $ case decode text of
        Right e | Just (JInt s) <- field "status" e, Just (JText m) <- field "message" e -> LynError (fromInteger s) m []
        _ -> LynError 500 text []

askFor :: Wire a => Text -> [Json] -> IO a
askFor op args = do
  j <- ask op args
  either (\e -> throwIO (LynError 500 (op <> ": " <> e) [])) pure (fromWire j)
