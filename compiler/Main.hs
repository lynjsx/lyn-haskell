{-# LANGUAGE OverloadedStrings #-}
-- | The command lynh
module Main (main) where

import Compiler.Build
import Compiler.Ghc
import Compiler.Graph
import Compiler.Lsp
import Compiler.Make
import Compiler.Project
import Compiler.Rename (noInfo)
import Compiler.Runtime
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.List
import Data.Maybe
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO.Utf8 qualified as T
import Lyn.Json
import Data.Time (UTCTime)
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.Posix.Process (executeFile)
import System.Process

main :: IO ()
main = do
  mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
  hSetBuffering stdout LineBuffering
  -- (GHC turns the signals into an exception, whose words say nothing to anybody)
  handle (\e -> if any (`isPrefixOf` displayException (e :: SomeException)) ["signal: ", "user interrupt"] then exitWith (ExitFailure 130) else throwIO e) $ getArgs >>= \case
    [] -> help
    [c] | c `elem` ["help", "--help", "-h"] -> help
        | c `elem` ["version", "--version", "-v"] -> putStrLn toolVersion
    ["runtime"] -> do { h <- findHome; es <- makeRuntime h.dir h.ghcLib 2; mapM_ (hPutStrLn stderr) es; unless (null es) exitFailure }
    "dev" : r -> dev r
    ["lsp"] -> lsp
    "serve" : r -> do
      (d, _) <- orStop (serveArgs r)
      p <- made Dev d
      handOver p ("serve" : r)
    "check" : r | "--json" `elem` r -> checkJson (folderOf r)
                | otherwise -> do { _ <- made Dev (folderOf r); putStrLn ("OK: " ++ folderOf r) }
    ["ast", d, f] -> ast d f
    ["graph", d, "--json"] -> config d >>= \case
      Left e -> stop (show' e)
      Right c -> readApp c >>= printJson . graphJson . analyse c
    "build" : r -> buildFor r
    "new" : r -> new r >>= \case { Left e -> stop e; Right t -> putStr t }
    ["schedule:run", n, d] -> made Dev d >>= \p -> handOver p ["schedule:run", n, d]
    ["schedule:run", n] -> made Dev "." >>= \p -> handOver p ["schedule:run", n, "."]
    c : r | "make:" `isPrefixOf` c -> make (drop 5 c) r >>= \case { Left e -> stop e; Right t -> putStr t }
          | c `elem` ["list", "migrate", "queue:work", "queue:stats", "schedule:list"] -> made Dev (folderOf r) >>= \p -> handOver p (c : r)
          | c `elem` ["ui:list", "ui:add", "clear"] -> do { h <- findHome; handOver (h.dir </> "build/lyn-host") (c : r) }
          | otherwise -> stop ("Unknown command " ++ c ++ ". See: lynh help")

help :: IO ()
help = putStr $ unlines
  [ "lynh: pages, server functions and browser code in one .lynh file, written in Haskell", ""
  , "  lynh new DIR [--template=default|minimal|api|saas] [--ext=lynh|lhas]   a new project"
  , "  lynh dev [DIR] [--port N] [--host A]     serve, and show each change as you save"
  , "  lynh serve [DIR] [--port N] [--host A]   compile once and serve"
  , "  lynh check [DIR] [--json]                only say what is wrong"
  , "  lynh build [DIR] [--out DIR]             one program that runs without GHC (default: build/)"
  , "  lynh list [DIR] [--json]                 pages, endpoints and functions, and who may use them"
  , "  lynh migrate [DIR] [--rollback]          run the migrations that are new"
  , "  lynh make:page|component|api|job|migration NAME"
  , "  lynh queue:work [DIR] [--once], queue:stats, schedule:list, schedule:run NAME [DIR]"
  , "  lynh ui:list, ui:add NAME [DIR]          components to copy into your project"
  , "  lynh lsp                                 the language server, started by your editor"
  , "  lynh clear [DIR]                         delete the cache folder"
  , "  lynh version" ]

stop :: String -> IO a
stop e = hPutStrLn stderr e >> exitWith (ExitFailure 1)

orStop :: Either String a -> IO a
orStop = either stop pure

folderOf :: [String] -> FilePath
folderOf = fromMaybe "." . find (not . isPrefixOf "-")

-- | The folder, and the words for the server
serveArgs :: [String] -> Either String (FilePath, [String])
serveArgs = go "." []
  where
    go d as = \case
      [] -> Right (d, reverse as)
      a : v : r | a `elem` ["--port", "--host"] -> go d (v : a : as) r
      a : r | any (`isPrefixOf` a) ["--port=", "--host="] -> go d (a : as) r
            | "-" `isPrefixOf` a -> Left ("lynh doesn't know " ++ a ++ ". Usage: lynh serve [DIR] [--port N] [--host ADDRESS]")
            | otherwise -> go a as r

handOver :: FilePath -> [String] -> IO a
handOver p as = hFlush stdout >> executeFile p False as Nothing

show' :: Err -> String
show' e = (if null e.file then "" else e.file ++ ":" ++ show e.line ++ ":" ++ show e.col ++ ": ") ++ e.message

config :: FilePath -> IO (Either Err Config)
config d = doesDirectoryExist d >>= \ok -> if ok then readConfig d else pure (Left (Err "" 1 1 "FILE" (d ++ " is not a folder")))

finish :: FilePath -> IO ()
finish o = renameFile (o </> "app.json.new") (o </> "app.json") >> renameFile (o </> "app.new") (o </> "app")

once :: Mode -> Bool -> FilePath -> IO (Either [Err] (Config, FilePath))
once mode links d = config d >>= \case
  Left e -> pure (Left [e])
  Right c -> do
    h <- findHome
    app <- analyse c <$> readApp c
    let job = (jobOf h mode c 2) { link = links }
    b <- withGhc job { jobInfo = Just noInfo } (build h mode app job)
    case b.program of
      Just p | null b.errors -> when links (finish (takeDirectory p)) >> pure (Right (c, dropExtension p))
      _ -> pure (Left b.errors)

made :: Mode -> FilePath -> IO FilePath
made m d = once m True d >>= \case
  Left es -> mapM_ (hPutStrLn stderr . show') es >> exitWith (ExitFailure 1)
  Right (_, p) -> do
    h <- findHome
    getExecutablePath >>= setEnv "LYN_TOOL_PATH"
    setEnv "LYNH_HOME" h.dir
    pure p

checkJson :: FilePath -> IO ()
checkJson d = do
  c <- config d
  files <- either (const (pure [])) (fmap (map (.rel)) . readApp) c
  r <- once Dev False d
  let es = either id (const []) r
      txt = JText . T.pack
      num = JInt . toInteger
      count f = length (filter ((== f) . (.file)) es)
      names = sortOn (\f -> (negate (count f), f)) (nub (files ++ [ e.file | e <- es, not (null e.file) ]))
  printJson (JObject
    [ ("files", num (length files))
    , ("problems", JList [ JObject [("file", txt e.file), ("line", num e.line), ("column", num e.col), ("message", txt e.message)] | e <- es ])
    , ("checked", JList [ JObject [("file", txt f), ("errors", num (count f)), ("warnings", num 0)] | f <- names ]) ])
  unless (null es) exitFailure

printJson :: Json -> IO ()
printJson = T.putStrLn . T.decodeUtf8 . encode

-- | For Studio: a file as it would be, from stdin. With "." only what is wrong in the file itself, else also what the
-- project doesn't have
ast :: FilePath -> FilePath -> IO ()
ast d f = do
  t <- T.unpack <$> T.getContents
  if d == "." then do
    let c = (configOf "." (JObject [])) { pages = Nothing }
        app = analyse c [Source (takeFileName f) t]
    printJson (astJson c app [ e | e <- app.errors, e.code /= "COMPONENT" ])
  else config d >>= \case
    Left e -> stop (show' e)
    Right c -> do
      there <- readApp c
      let r = makeRelative c.root (if isAbsolute f then f else c.root </> f)
          app = analyse c (Source r t : [ s | s <- there, s.rel /= r ])
      printJson (astJson c app { modules = [ m | m <- app.modules, m.rel == r ] } [ e | e <- app.errors, e.file == r ])

-- ------------------------------------------------------------------------------------------------ build

buildFor :: [String] -> IO ()
buildFor r0 = do
  let go d o = \case
        "--out" : x : r -> go d (Just x) r
        a : r | Just x <- stripPrefix "--out=" a -> go d (Just x) r
              | "-" `isPrefixOf` a -> Left ("build doesn't know " ++ a ++ ". Usage: lynh build [DIR] [--out DIR]")
              | otherwise -> go a o r
        [] -> Right (d, fromMaybe (d </> "build") o)
  (d, out) <- orStop (go "." Nothing r0)
  createDirectoryIfMissing True out
  same <- (==) <$> canonicalizePath d <*> canonicalizePath out
  own <- doesDirectoryExist (out </> "ui")
  when (same || own) $ stop "The build goes into a folder of its own, and this one holds the app: --out build"
  once Release True d >>= \case
    Left es -> mapM_ (hPutStrLn stderr . show') es >> exitWith (ExitFailure 1)
    Right (c, p) -> do
      copyFile p (out </> "app.new") >> renameFile (out </> "app.new") (out </> "app")
      copyFile (takeDirectory p </> "app.json") (out </> "app.json")
      let keep = case c.json of { JObject l -> [ kv | kv@(k, _) <- l, k `notElem` ["cache", "public", "migrations"] ]; _ -> [] }
      T.writeFile (out </> "lyn.json") (T.decodeUtf8 (encode (JObject (keep ++ [("public", JText "public"), ("migrations", JText "database/migrations")]))))
      forM_ [(c.publicDir, "public"), (c.migrations, "database/migrations")] $ \(from, to) -> doesDirectoryExist from >>= \ok -> when ok (copyTree from (out </> to))
      putStrLn ("Built " ++ out ++ ". It needs APP_KEY and LYN_ENV=production in its surroundings, or in " ++ out ++ "/.env: " ++ out ++ "/app --port 8080")

copyTree :: FilePath -> FilePath -> IO ()
copyTree a b = do
  createDirectoryIfMissing True b
  ns <- listDirectory a
  forM_ ns $ \n -> do
    link' <- pathIsSymbolicLink (a </> n)
    dir <- doesDirectoryExist (a </> n)
    unless (link' || n == ".DS_Store") $ if dir then copyTree (a </> n) (b </> n) else copyFile (a </> n) (b </> n)

-- ------------------------------------------------------------------------------------------------ dev

-- | GHC stays loaded and compiles what changed; the server is a program of its own, which goes on as the new one
dev :: [String] -> IO ()
dev r = do
  (d, words') <- orStop (serveArgs r)
  h <- findHome
  c0 <- config d >>= either (stop . show') pure
  self <- getExecutablePath
  let job0 = jobOf h Dev c0 2
      out = takeDirectory job0.output
      -- (names that no file of an app has: "cache" may be a folder that others use too)
      errs = out </> "lyn-errors.json"
      stamp = out </> "lyn-stamp"
      app = out </> "app"
  createDirectoryIfMissing True out
  setEnv "LYN_APP_STAMP" stamp
  setEnv "LYN_APP_ERRORS" errs
  setEnv "LYN_TOOL_PATH" self
  setEnv "LYNH_HOME" h.dir
  child <- newMVar Nothing
  let killChild = modifyMVar_ child $ \case
        Nothing -> pure Nothing
        Just (p, _) -> do { terminateProcess p; _ <- waitForProcess p; pure Nothing }
      start prog = do
        killChild
        (_, _, _, p) <- createProcess (proc prog ("serve" : d : words')) { delegate_ctlc = False }
        modifyMVar_ child (const (pure (Just (p, prog))))
  let say es = do
        T.writeFile (errs ++ ".new") (T.decodeUtf8 (encode (JList (map (errJson c0) es))))
        renameFile (errs ++ ".new") errs
      tell = getChanges c0 >>= \x -> T.writeFile stamp (T.pack (show (length x))) >> pure ()
      look run seen = do
        now <- getChanges c0
        if Just now == seen then do
          ended <- readMVar child >>= maybe (pure Nothing) (getProcessExitCode . fst)
          case ended of
            Just code -> exitWith code -- the port is taken, or it was stopped
            Nothing -> threadDelay 200000 >> look run seen
        else do
          cfg <- config d
          es <- case cfg of
            Left e -> pure [e]
            Right c -> do
              src <- try (readApp c) :: IO (Either IOException [Source])
              case src of
                Left _ -> pure [] -- a file went away while it was read: the next look sees it
                Right s -> do
                  b <- build h Dev (analyse c s) job0 run
                  when (isJust b.program) (finish out)
                  pure b.errors
          mapM_ (hPutStrLn stderr . show') es
          running <- fmap snd <$> readMVar child
          if null es then do
            there <- doesFileExist errs
            when there (removeFile errs)
            if running == Just app then tell else start app
          else do
            say es
            if isNothing running then start (h.dir </> "build/lyn-host") else tell
          look run (Just now)
  there <- doesFileExist errs
  when there (removeFile errs)
  withGhc job0 { jobInfo = Just noInfo } (\run -> look run Nothing) `finally` killChild

-- | What the sources are like now: a change of any of it means another look
getChanges :: Config -> IO [(FilePath, String)]
getChanges c = do
  fs <- (("lyn.json" :) . map (.rel) <$> readNames c)
  forM fs $ \f -> do
    t <- try (getModificationTime (c.root </> f)) :: IO (Either IOException UTCTime)
    s <- try (getFileSize (c.root </> f)) :: IO (Either IOException Integer)
    pure (f, either (const "") show t ++ either (const "") show s)
