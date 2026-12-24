{-# LANGUAGE OverloadedStrings #-}
-- | lynh lsp: what is wrong while you type, completion, hover and definition, for any editor that speaks the Language
-- Server Protocol. It compiles the texts of the editor in a temporary folder of its own; the project isn't touched.
module Compiler.Lsp (lsp) where

import Compiler.Build
import Compiler.Front (Kind (..), Pos (..), Tok (..))
import Compiler.Ghc
import Compiler.Graph (ownerOf)
import Compiler.Project
import Compiler.Rename (noInfo)
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Char
import Data.IORef
import Data.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO.Utf8 qualified as T
import Lyn.Json
import Numeric (readHex, showHex)
import System.Directory
import System.Exit
import System.FilePath
import System.IO hiding (utf16)
import System.Posix.Process (exitImmediately, getProcessID)
import System.Posix.Signals

-- | A file that is open in the editor
data Doc = Doc { uri :: String, path :: FilePath, version :: Json, text :: String }

-- | One project: what it was when it last could be read, the types that GHC found, and a sign that something changed
data Project = Project { app :: IORef App, types :: IORef Types, bell :: MVar () }

-- | A name of the library: where it is, its type, what is said about it
data Known = Known { as, signature, about :: String, at :: (FilePath, Int) }

data Server = Server { docs :: MVar (Map FilePath Doc), projects :: MVar (Map FilePath Project), out :: MVar (), home :: Home, temp :: FilePath, library :: [Known] }

lsp :: IO ()
lsp = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hSetBuffering stdout (BlockBuffering Nothing)
  h <- findHome
  pid <- getProcessID
  tmp <- (</> ("lynh-lsp-" ++ show pid)) <$> getTemporaryDirectory
  s <- Server <$> newMVar Map.empty <*> newMVar Map.empty <*> newMVar () <*> pure h <*> pure tmp <*> libraryOf h
  let leave c = removePathForcibly tmp >> exitImmediately c
  forM_ [sigTERM, sigINT, sigHUP] $ \g -> installHandler g (Catch (leave (ExitFailure 143))) Nothing
  loop s `catch` \e -> hPutStrLn stderr ("lynh lsp: " ++ displayException (e :: SomeException))
  leave ExitSuccess

-- ------------------------------------------------------------------------------------------------ messages

-- | Until the editor says exit, or is gone
loop :: Server -> IO ()
loop s = headers Nothing >>= \case
  Nothing -> pure ()
  Just n -> do
    body <- BS.hGet stdin n
    if BS.length body < n then pure () else case decode (T.decodeUtf8Lenient body) of
      Left _ -> loop s
      Right m | method m == "exit" -> pure ()
              | otherwise -> handleOne s m >> loop s
  where
    method m = textAt ["method"] m
    headers n = do
      end <- isEOF
      if end then pure Nothing else do
        l <- BC.filter (/= '\r') <$> BC.getLine
        if BS.null l then maybe (headers Nothing) (pure . Just) n
          else headers (case BC.break (== ':') l of { (k, v) | BC.map toLower k == "content-length" -> fst <$> BC.readInt (BC.dropWhile (== ' ') (BC.drop 1 v)); _ -> n })

send :: Server -> [(T.Text, Json)] -> IO ()
send s m = withMVar s.out $ \_ -> do
  let b = encode (JObject (("jsonrpc", JText "2.0") : m))
  BS.hPut stdout (BC.pack ("Content-Length: " ++ show (BS.length b) ++ "\r\n\r\n") <> b)
  hFlush stdout

handleOne :: Server -> Json -> IO ()
handleOne s m = case (field "id" m, textAt ["method"] m) of
  (Just i, "") -> i `seq` pure () -- an answer to something we never ask
  (Just i, k) -> do
    r <- try (evaluate =<< request s k (fromMaybe JNull (field "params" m))) :: IO (Either SomeException (Maybe Json))
    send s (("id", i) : case r of
      Right (Just j) -> [("result", j)]
      Right Nothing -> [("error", JObject [("code", JInt (-32601)), ("message", JText ("Method not found: " <> T.pack k))])]
      Left e -> [("error", JObject [("code", JInt (-32603)), ("message", JText (T.pack (displayException e)))])])
  (Nothing, k) -> notified s k (fromMaybe JNull (field "params" m))

request :: Server -> String -> Json -> IO (Maybe Json)
request s k ps = case k of
  "initialize" -> pure (Just (JObject
    [ ("capabilities", JObject
        [ ("textDocumentSync", JObject [("openClose", JBool True), ("change", JInt 1), ("save", JBool True)])
        , ("completionProvider", JObject [("triggerCharacters", JList (map JText ["<", ".", "@", " "]))])
        , ("hoverProvider", JBool True), ("definitionProvider", JBool True), ("documentSymbolProvider", JBool True) ])
    , ("serverInfo", JObject [("name", JText "lynh"), ("version", JText (T.pack toolVersion))]) ]))
  "shutdown" -> pure (Just JNull)
  "textDocument/completion" -> Just <$> here (JList []) (completion s)
  "textDocument/hover" -> Just <$> here JNull (hover s)
  "textDocument/definition" -> Just <$> here JNull (definition s)
  "textDocument/documentSymbol" -> Just <$> here (JList []) (\(d :: Doc) (_ :: Pos) -> do
    a <- projectOf s d.path >>= \(_, p) -> readIORef p.app
    pure (JList [ JObject [("name", str f.name), ("detail", str (fromMaybe "" f.typeText)), ("kind", JInt (if isComponent f then 5 else 12)), ("range", r), ("selectionRange", r)] | m <- moduleAt a d.path, f <- m.funs, let r = spanOf d.text f.pos (length f.name) ]))
  _ -> pure Nothing
  where
    here :: Json -> (Doc -> Pos -> IO Json) -> IO Json
    here none f = do
      ds <- readMVar s.docs
      let u = textAt ["textDocument", "uri"] ps
          l = intAt ["position", "line"] ps + 1
      maybe (pure none) (\(d :: Doc) -> f d (Pos l (fromUtf16 (lineOf d.text l) (intAt ["position", "character"] ps) + 1))) (Map.lookup (pathOf u) ds)

notified :: Server -> String -> Json -> IO ()
notified s k ps = case k of
  "textDocument/didOpen" -> put (textAt ["textDocument", "text"] ps)
  "textDocument/didChange" | Just (JList l) <- field "contentChanges" ps, c : _ <- reverse l -> put (textAt ["text"] c)
  "textDocument/didSave" -> ring
  "textDocument/didClose" -> do
    modifyMVar_ s.docs (pure . Map.delete file)
    publish s (Doc uri' file JNull "") []
    ring
  _ -> pure ()
  where
    uri' = textAt ["textDocument", "uri"] ps
    file = pathOf uri'
    ring = projectOf s file >>= \(_, p) -> void (tryPutMVar p.bell ())
    put t = do
      modifyMVar_ s.docs (pure . Map.insert file (Doc uri' file (fromMaybe JNull (field "textDocument" ps >>= field "version")) (filter (/= '\r') t)))
      ring

publish :: Server -> Doc -> [Err] -> IO ()
publish s d es = send s
  [ ("method", JText "textDocument/publishDiagnostics")
  , ("params", JObject ([("uri", str d.uri)] ++ [ ("version", d.version) | JInt _ <- [d.version] ] ++
      [("diagnostics", JList [ JObject [("range", rangeOf d.text (Pos e.line e.col)), ("severity", JInt 1), ("source", JText (if e.code == "HASKELL" then "ghc" else "lyn")), ("code", str e.code), ("message", str e.message)] | e <- es ])])) ]

-- ------------------------------------------------------------------------------------------------ projects

-- | The folder with lyn.json above the file; a file without one is a project of its own
rootOf :: FilePath -> IO (FilePath, Bool)
rootOf f = go (15 :: Int) (takeDirectory f)
  where go n d = do
          ok <- doesFileExist (d </> "lyn.json")
          if ok then pure (d, True) else if n == 0 || takeDirectory d == d then pure (f, False) else go (n - 1) (takeDirectory d)

projectOf :: Server -> FilePath -> IO (FilePath, Project)
projectOf s f = do
  (root, whole) <- rootOf f
  modifyMVar s.projects $ \ps -> case Map.lookup root ps of
    Just p -> pure (ps, (root, p))
    Nothing -> do
      c <- if whole then either (const (configOf root (JObject []))) id <$> readConfig root else pure (configOf (takeDirectory f) (JObject [])) { pages = Nothing }
      p <- Project <$> newIORef (App c [] [] [] Nothing Nothing) <*> newIORef Map.empty <*> newEmptyMVar
      src <- texts s whole c f
      writeIORef p.app (analyse c src)
      _ <- forkIO (worker s whole f (s.temp </> show (Map.size ps)) p)
      pure (Map.insert root p ps, (root, p))

-- | What the editor has stands for what is on the disk
texts :: Server -> Bool -> Config -> FilePath -> IO [Source]
texts s whole c f = do
  ds <- readMVar s.docs
  onDisk <- if whole then either (\e -> const [] (e :: IOException)) id <$> try (readApp c) else pure []
  let rel' p = makeRelative c.root p
      open' = [ Source (rel' d.path) d.text | d <- Map.elems ds, if whole then not (isAbsolute (rel' d.path)) && (maybe True (const True) c.pages) else d.path == f ]
  pure (sortOn (.rel) (open' ++ [ x | x <- onDisk, x.rel `notElem` map (.rel) open' ]))

-- | Compiles again and again, always the newest text
worker :: Server -> Bool -> FilePath -> FilePath -> Project -> IO ()
worker s whole f dir p = do
  createDirectoryIfMissing True dir
  c <- (.config) <$> readIORef p.app
  let job = (jobOf s.home Dev c { cache = dir } 1) { link = False, jobInfo = Just noInfo, typesTo = Just p.types }
      looking run = do
        takeMVar p.bell
        threadDelay 120000
        _ <- tryTakeMVar p.bell
        cfg <- if whole then readConfig c.root else pure (Right c)
        case cfg of
          Left _ -> looking run
          Right c1 -> do
            let c2 = c1 { cache = dir }
            before <- readMVar s.docs
            a0 <- analyse c2 <$> texts s whole c2 f
            let a = a0 { errors = [ e | e <- a0.errors, whole || e.code /= "COMPONENT" ] } :: App
            modifyIORef' p.app (\old -> a { modules = [ if any (\e -> e.file == m.rel && e.code == "SYNTAX") a.errors then fromMaybe m (find ((== m.rel) . (.rel)) old.modules) else m | m <- a.modules ] })
            es <- if null a.errors then (.errors) <$> run a else pure a.errors
            newer <- not <$> isEmptyMVar p.bell
            unless newer $ forM_ (Map.elems before) $ \d -> do
              now <- Map.lookup d.path <$> readMVar s.docs
              let r = makeRelative c.root d.path
              when (isJust now && any ((== r) . (.rel)) a.modules) (publish s d [ e | e <- es, e.file == r ])
            looking run
      withoutGhc e = do
        hPutStrLn stderr ("lynh lsp: GHC can't be started, so the editor shows only what Lyn finds: " ++ displayException (e :: SomeException))
        _ <- tryPutMVar p.bell ()
        looking (const (pure (Built [] Nothing JNull)))
  withGhc job (\ghc -> do
    -- GHC took the signals for itself
    let leave = removePathForcibly s.temp >> exitImmediately (ExitFailure 143)
    forM_ [sigTERM, sigINT, sigHUP] $ \g -> installHandler g (Catch leave) Nothing
    looking (\a -> build s.home Dev a job ghc)) `catch` withoutGhc

moduleAt :: App -> FilePath -> [Module]
moduleAt a f = [ m | m <- a.modules, m.rel == makeRelative a.config.root f ]

-- ------------------------------------------------------------------------------------------------ places

str :: String -> Json
str = JText . T.pack

textAt :: [T.Text] -> Json -> String
textAt ks j = case foldM (flip field) j ks of { Just (JText t) -> T.unpack t; _ -> "" }
intAt :: [T.Text] -> Json -> Int
intAt ks j = case foldM (flip field) j ks of { Just (JInt n) -> fromInteger n; _ -> 0 }

lineOf :: String -> Int -> String
lineOf t n = fromMaybe "" (listToMaybe (drop (n - 1) (lines t)))

-- | The protocol counts UTF-16 units
utf16 :: String -> Int
utf16 = sum . map (\c -> if ord c > 0xFFFF then 2 else 1)
fromUtf16 :: String -> Int -> Int
fromUtf16 l n = go 0 0 l where { go k at = \case { c : r | at < n -> go (k + 1) (at + (if ord c > 0xFFFF then 2 else 1)) r; _ -> k :: Int } }

spanOf :: String -> Pos -> Int -> Json
spanOf t p n = JObject [("start", place (p.col - 1)), ("end", place (p.col - 1 + n))]
  where l = lineOf t p.line
        place k = JObject [("line", JInt (toInteger (p.line - 1))), ("character", JInt (toInteger (utf16 (take k l))))]

-- | The word at a place, or the rest of the line
rangeOf :: String -> Pos -> Json
rangeOf t p = spanOf t p (max 1 (if null word then length (dropWhileEnd isSpace rest) else length word))
  where rest = drop (p.col - 1) (lineOf t p.line)
        word = takeWhile (\c -> isAlphaNum c || c `elem` ("_'" :: String)) rest

pathOf :: String -> FilePath
pathOf u = T.unpack (T.decodeUtf8Lenient (BS.pack (go (fromMaybe u (stripPrefix "file://" u)))))
  where go = \case
          '%' : a : b : r | [(n, "")] <- readHex [a, b] -> n : go r
          c : r -> BS.unpack (T.encodeUtf8 (T.singleton c)) ++ go r
          [] -> []

uriOf :: FilePath -> String
uriOf f = "file://" ++ concatMap (\b -> let c = chr (fromIntegral b) in if isAscii c && (isAlphaNum c || c `elem` ("/-_.~" :: String)) then [c] else '%' : (if b < 16 then "0" else "") ++ map toUpper (showHex b "")) (BS.unpack (T.encodeUtf8 (T.pack f)))

-- | The name at the cursor, and what stands before it
nameAt :: Doc -> Pos -> Maybe (Pos, String, String)
nameAt d p = if null whole || not (nameish (last whole)) then Nothing else Just (Pos p.line (length start + 1), whole, start)
  where
    l = lineOf d.text p.line
    (a, b) = splitAt (p.col - 1) l
    back = takeWhile nameish (reverse a)
    word = reverse back ++ takeWhile nameish b
    -- T.toUpper is one name, item.name is two
    before = dropEnd (length back) a
    (whole, start) = prefixed word before
    prefixed w s = case reverse s of
      '.' : r | m@(_ : _) <- reverse (takeWhile nameish r), isUpper (head' m) -> prefixed (m ++ "." ++ w) (dropEnd (length m + 1) s)
      _ -> (w, s)
    head' = fromMaybe ' ' . listToMaybe
    nameish c = isAlphaNum c || c == '_' || c == '\''

dropEnd :: Int -> [a] -> [a]
dropEnd n = reverse . drop n . reverse

-- ------------------------------------------------------------------------------------------------ what a name is

data Found = Found { title, body :: String, target :: Maybe (FilePath, Pos, Int) }

find' :: Server -> Doc -> Pos -> IO (Maybe Found)
find' s d p = case nameAt d p of
  Nothing -> pure Nothing
  Just (start, n, before) -> do
    (_, pr) <- projectOf s d.path
    a <- readIORef pr.app
    ts <- readIORef pr.types
    let c = a.config
        me = moduleAt a d.path
        typed = [ t | (at', x, t) <- places', at' == (start.line, start.col), x == lastPart n ]
        own m f = Found (f.name ++ maybe "" (" :: " ++) f.typeText) (unwords (words f.doc) ++ (if null f.anns then "" else "\n\n" ++ intercalate "\n" [ "`@" ++ x.name ++ "`" | x <- f.anns ]) ++ "\n\n" ++ m.rel) (Just (c.root </> m.rel, f.pos, length f.name))
        everywhere = me ++ [ m | m <- a.modules, m.rel `notElem` map (.rel) me ]
        dataOf m x = Found ("data " ++ x.name ++ " = " ++ (if null x.constructor then "…" else x.constructor ++ " { " ++ intercalate ", " [ k ++ " :: " ++ t | (k, t) <- x.fields ] ++ " }")) m.rel (Just (c.root </> m.rel, x.pos, 4))
        isTag = "<" `isSuffixOf` before || "</" `isSuffixOf` before
        dotted = "." `isSuffixOf` before && maybe False (\q -> nameish q || q `elem` (")]" :: String)) (listToMaybe (drop 1 (reverse before)))
        nameish q = isAlphaNum q || q `elem` ("_'" :: String)
        lower x = case x of { q : r -> toLower q : r; [] -> [] }
        fromFuns = [ own m f | m <- everywhere, f <- m.funs, f.name == lastPart n || isTag && f.name == lower (lastPart n), '.' `notElem` n || take (length n - length (lastPart n) - 1) n == m.name || isUpper (headOr n) ]
        locals = [ Found (n ++ maybe "" (" :: " ++) (listToMaybe (typed ++ [ t | (at', x, t) <- places', at' == (b.line, b.col), x == n ] ++ [ t | ((l, _), x, t) <- places', x == n, l >= b.line ]))) "" (Just (d.path, b, length n))
                 | m <- me, Just f <- [ownerOf m start], b : _ <- [reverse [ t.pos | t : r <- tails m.toks, t.kind == KName, t.text == n, t.pos >= f.pos, t.pos <= start, t.pos /= f.pos, binds t r ]] ]
        places' = Map.findWithDefault [] (takeFileKey a d.path) ts
        -- x <- ..., (x, y) = ..., \x -> ..., Just x -> ...
        binds t r = case dropWhile (\u -> u.pos.line == t.pos.line && (u.kind == KName || u.text `elem` ["(", ")", ",", "_", "[", "]", ":", "@"])) r of
          u : _ -> u.pos.line == t.pos.line && u.text `elem` ["<-", "=", "->"]
          [] -> False
        fromDatas = [ dataOf m x | m <- everywhere, x <- m.datas, x.name == lastPart n || x.constructor == lastPart n ]
        fields' = [ Found (k ++ " :: " ++ t) ("a field of " ++ x.name) (Just (c.root </> m.rel, x.pos, 4)) | m <- everywhere, x <- m.datas, (k, t) <- x.fields, k == n ]
        lib = [ Found (k.as ++ " :: " ++ k.signature) (k.about ++ "\n\nLyn") (Just (fst k.at, Pos (snd k.at) 1, 1)) | k <- s.library, k.as == n ]
        anyType = [ Found (n ++ " :: " ++ t) "" Nothing | t <- typed ]
        isAnn = "@" `isSuffixOf` before && "--" `isPrefixOf` dropWhile isSpace before
        anns' = [ Found ("-- @" ++ x) ("Example: `" ++ ex ++ "`") Nothing | (x, _, _, _, ex) <- annSpecs, x == n ]
        shadowed = [ () | m <- me, Just f <- [ownerOf m start], n `elem` f.params ]
    pure (listToMaybe (if isAnn then anns' else if dotted then fields' ++ anyType else if isTag then fromFuns
      else (if null shadowed then [] else locals) ++ [ x | '.' `notElem` n, x <- topLevel me n fromFuns locals ] ++ fromFuns ++ fromDatas ++ lib ++ locals ++ anyType))
  where
    -- a name that the function binds itself comes before one of another file
    topLevel me n funs' locals = if any (\m -> any ((== n) . (.name)) m.funs) me then funs' else locals
    headOr = fromMaybe ' ' . listToMaybe

lastPart :: String -> String
lastPart = reverse . takeWhile (/= '.') . reverse

takeFileKey :: App -> FilePath -> FilePath
takeFileKey a = makeRelative a.config.root

hover :: Server -> Doc -> Pos -> IO Json
hover s d p = find' s d p >>= \case
  Nothing -> pure JNull
  Just f -> pure (JObject [("contents", JObject [("kind", JText "markdown"), ("value", str ("```haskell\n" ++ f.title ++ "\n```" ++ (if null f.body then "" else "\n" ++ f.body)))])])

definition :: Server -> Doc -> Pos -> IO Json
definition s d p = find' s d p >>= \case
  Just Found { target = Just (f, at', n) } -> do
    ds <- readMVar s.docs
    t <- maybe (either (\e -> const "" (e :: IOException)) T.unpack <$> try (T.readFile f)) (pure . (.text)) (Map.lookup f ds)
    pure (JObject [("uri", str (uriOf f)), ("range", spanOf t at' n)])
  _ -> pure JNull

-- ------------------------------------------------------------------------------------------------ completion

completion :: Server -> Doc -> Pos -> IO Json
completion s d p = do
  (_, pr) <- projectOf s d.path
  a <- readIORef pr.app
  ts <- readIORef pr.types
  let l = take (p.col - 1) (lineOf d.text p.line)
      nameish c = isAlphaNum c || c `elem` ("_'" :: String)
      typed = reverse (takeWhile nameish (reverse l))
      before = dropEnd (length typed) l
      me = moduleAt a d.path
      everywhere = me ++ [ m | m <- a.modules, m.rel `notElem` map (.rel) me ]
      comps = nubBy (\x y -> x.name == y.name) [ f | m <- everywhere, f <- m.funs, isComponent f, not (any (`hasAnn` f) ["Page", "Layout", "NotFound"]) ]
      upper x = case x of { c : r -> toUpper c : r; [] -> [] }
      item kind n detail about = (n, JObject ([("label", str n), ("kind", JInt kind), ("detail", str detail)] ++ [ ("documentation", str about) | not (null about) ]))
      funItem f = item 3 f.name (fromMaybe "" f.typeText) f.doc
      prefixModule = case reverse before of { '.' : r | m@(c : _) <- reverse (takeWhile (\x -> nameish x || x == '.') r), isUpper c -> Just m; _ -> Nothing }
      owner = case reverse before of { '.' : r | v@(c : _) <- reverse (takeWhile nameish r), not (isUpper c) -> Just v; '.' : c : _ | c `elem` (")]" :: String) -> Just ""; _ -> Nothing }
      -- the type of the variable, as GHC last saw it: State Item, Maybe Item and [Item] all name Item
      ofType v = case [ words (map (\c -> if nameish c || c == '.' then c else ' ') t) | (at', x, t) <- reverse (Map.findWithDefault [] (takeFileKey a d.path) ts), x == v, fst at' <= p.line ] of { w : _ -> map lastPart w; [] -> [] }
      fieldsOf v = let datas' = [ x | m <- everywhere, x <- m.datas ]
                       right = [ x | x <- datas', x.name `elem` ofType v ]
                   in [ item 5 k t ("a field of " ++ x.name) | x <- if null right then datas' else right, (k, t) <- x.fields ]
      tagOpen = insideTag (unlines (take (p.line - 1) (lines d.text)) ++ l)
      isAnn = "@" `isSuffixOf` before && "--" `isPrefixOf` dropWhile isSpace before
      items
        | isAnn = [ item 14 n ex "" | (n, _, _, _, ex) <- annSpecs ]
        | "<" `isSuffixOf` before || "</" `isSuffixOf` before = [ item 7 (upper f.name) (fromMaybe "" f.typeText) f.doc | f <- comps ] ++ [ item 10 t "" "" | t <- htmlTags ]
        | Just m <- prefixModule = [ item 3 (drop (length m + 1) k.as) k.signature k.about | k <- s.library, (m ++ ".") `isPrefixOf` k.as ] ++ [ funItem f | x <- a.modules, x.name == m, f <- x.funs ]
        | Just v <- owner = fieldsOf v
        | Just t <- tagOpen = [ item 10 n (t' ++ " of <" ++ t ++ ">") "" | f <- comps, upper f.name == t || f.name == t, (n, t') <- zip f.params f.paramTypes, not (null n) ]
            ++ [ x | isLower (fromMaybe 'A' (listToMaybe t)), x <- [ item 10 e "a handler" "" | e <- events ] ++ [ item 10 e "" "" | e <- ["class", "id", "key", "style", "href", "type", "name", "value", "checked", "disabled", "required", "placeholder"] ] ]
        | null typed = []
        | otherwise =
            nub' [ item 6 t.text "" "" | m <- me, Just f <- [ownerOf m p], t <- m.toks, t.kind == KName, '.' `notElem` t.text, t.pos >= f.pos, ownerName m t.pos == Just f.name, t.text /= typed ]
            ++ [ funItem f | m <- everywhere, f <- m.funs, not (isComponent f) || m.rel `elem` map (.rel) me ]
            ++ [ item 7 x.name "data" m.rel | m <- everywhere, x <- m.datas ]
            ++ [ item 3 k.as k.signature k.about | k <- s.library, '.' `notElem` k.as ]
            ++ [ item 9 m "" full | (full, m) <- preludeImports ]
            ++ [ item 14 k "" "" | k <- ["case", "data", "deriving", "do", "else", "if", "import", "let", "newtype", "then", "where", "return", "pure"] ]
      ownerName m q = (.name) <$> ownerOf m q
  pure (JList (map snd (nubOrd [ x | x@(n, _) <- items, map toLower typed `isPrefixOf` map toLower n ])))
  where
    nub' = nubBy (\x y -> fst x == fst y)
    nubOrd xs = Map.elems (Map.fromListWith (\_ old -> old) [ (n, x) | x@(n, _) <- xs ])

-- | The tag whose attributes the end of the text is in
insideTag :: String -> Maybe String
insideTag t = go (0 :: Int) "" (reverse t)
  where
    go n after = \case
      '>' : '-' : r -> go n ('-' : '>' : after) r
      '>' : _ | n == 0 -> Nothing
      '}' : r -> go (n + 1) ('}' : after) r
      '{' : r | n > 0 -> go (n - 1) ('{' : after) r
              | otherwise -> Nothing
      '"' : r | (q, _ : r') <- break (== '"') r -> go n ('"' : reverse q ++ '"' : after) r'
              | otherwise -> Nothing
      '<' : _ | n == 0 -> let w = takeWhile (\c -> isAlphaNum c || c `elem` ("-_." :: String)) after in if not (isAlpha (fromMaybe ' ' (listToMaybe w))) || w == after then Nothing else Just w
      '\n' : '\n' : _ -> Nothing
      c : r -> go n (c : after) r
      [] -> Nothing

events, htmlTags :: [String]
events = ["onClick", "onInput", "onChange", "onSubmit", "onKeyDown", "onKeyUp", "onFocus", "onBlur", "onMouseEnter", "onMouseLeave", "onDragStart", "onDragOver", "onDrop", "onScroll"]
htmlTags = ["a", "article", "aside", "button", "code", "dd", "div", "dl", "dt", "fieldset", "footer", "form", "h1", "h2", "h3", "h4", "header", "hr", "img", "input", "label", "legend", "li", "link", "main", "meta", "nav", "ol", "option", "p", "pre", "section", "select", "small", "span", "strong", "style", "svg", "table", "tbody", "td", "textarea", "th", "thead", "time", "tr", "ul", "video"]

-- ------------------------------------------------------------------------------------------------ the library

-- | The names that an app may use, read from Lyn's own sources
libraryOf :: Home -> IO [Known]
libraryOf h = concat <$> forM (("Lyn", "Lyn.hs") : ("Lyn", "Lyn/Server.hs") : ("Lyn", "Lyn/Browser.hs") : [ (short, map (\c -> if c == '.' then '/' else c) m ++ ".hs") | (m, short) <- preludeImports, "Lyn." `isPrefixOf` m ]) (\(short, f) -> do
  t <- either (\e -> const "" (e :: IOException)) T.unpack <$> try (T.readFile (h.dir </> "lib" </> f))
  let exported = names (takeWhile' "where" t)
      go doc = \case
        (_, '-' : '-' : ' ' : '|' : c) : r -> go [c] r
        (_, '-' : '-' : c) : r | not (null doc) -> go (c : doc) r
        (i, l) : r | not (null l), not (isSpace (headOr l)), (ns, ty) <- breakSig l, not (null ty) ->
          [ Known { as = if short == "Lyn" then n else short ++ "." ++ n, signature = ty, about = unwords (words (intercalate "\n" (reverse doc))), at = (h.dir </> "lib" </> f, i) } | n <- ns, n `elem` exported ] ++ go doc r
        (_, l) : r -> go (if null l || not (isSpace (headOr l)) then [] else doc) r
        [] -> []
  pure (go [] (zip [1 ..] (lines t))))
  where
    headOr = fromMaybe ' ' . listToMaybe
    names = words . map (\c -> if isAlphaNum c || c `elem` ("_'=+-%<~" :: String) then c else ' ')
    takeWhile' w t = unwords (takeWhile (/= w) (words (intercalate "\n" (dropWhile (not . isPrefixOf "module ") (lines t)))))
    breakSig l = case breakOn' " :: " l of
      Just (a, ty) | all (\c -> isAlphaNum c || c `elem` ("_', ()=+-%<~" :: String)) a -> (names a, ty)
      _ -> ([], "")
    breakOn' w l = listToMaybe [ (take i l, drop (i + length w) l) | i <- [0 .. length l - length w], w `isPrefixOf` drop i l ]
