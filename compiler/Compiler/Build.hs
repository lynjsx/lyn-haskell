{-# LANGUAGE OverloadedStrings #-}
-- | From the sources to a program: the Haskell of each file, GHC, the browser's code of each component, app.json.
module Compiler.Build (Home (..), Mode (..), Built (..), findHome, jobOf, build, errJson, toolVersion) where

import Compiler.Front (Pos (..))
import Compiler.Ghc
import Compiler.Graph
import Compiler.Js
import Compiler.Project hiding (Wire)
import Compiler.Rename (Info (..))
import Compiler.Runtime
import Control.Exception
import Control.Monad
import Data.Bits
import Data.ByteString qualified as BS
import Data.Char
import Data.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Time
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Word
import Lyn.Json
import Numeric (showHex)
import System.Directory
import System.Environment
import System.FilePath
import System.Process

toolVersion :: String
toolVersion = "0.1.0"

-- | Where lynh's own files are: the library, the server, GHC
-- | made: when this lynh was made; asked at the start, since another one may take its place while lynh dev runs
data Home = Home { dir, ghcLib :: FilePath, made :: UTCTime }

data Mode = Dev | Release deriving (Eq, Show)

data Built = Built { errors :: [Err], program :: Maybe FilePath, manifest :: Json }

findHome :: IO Home
findHome = do
  self <- getExecutablePath >>= canonicalizePath
  time <- getModificationTime self
  given <- lookupEnv "LYNH_HOME"
  let h = fromMaybe (takeDirectory (takeDirectory self)) given
  l <- lookupEnv "LYNH_GHC_LIBDIR"
  g <- try (T.readFile (h </> "build/ghc-libdir")) :: IO (Either IOException Text)
  pure (Home h (fromMaybe (either (const "") (T.unpack . T.strip) g) l) time)

outOf :: Mode -> Config -> FilePath
outOf m c = c.cache </> (if m == Dev then "dev" else "release")

jobOf :: Home -> Mode -> Config -> Int -> Job
jobOf h mode c n = Job
  { libdir = h.ghcLib, packageDb = h.dir </> "build/db", outDir = o </> "o", srcDir = o </> "src", jsDir = o </> "js", optimise = mode == Release, link = True
  , output = o </> "app.new"
  , linkArgs = [o </> "main.o", h.dir </> "build/liblynhost.a", "-lsqlite3"], targets = [], jobInfo = Nothing, extra = ["-package", "lyn"], threads = n, typesTo = Nothing }
  where o = outOf mode c

hashOf :: String -> String
hashOf s = showHex (BS.foldl' (\h b -> (h `xor` fromIntegral b) * 1099511628211) (14695981039346656037 :: Word64) (T.encodeUtf8 (T.pack s))) ""

-- | Is it a file that build wrote? They end in two lines with a stamp. The folder may be the app's own, too ("cache" in lyn.json)
madeHere :: FilePath -> IO Bool
madeHere f = do
  t <- try (T.readFile f) :: IO (Either IOException Text)
  pure $ case reverse . T.lines <$> t of
    Right (a : b : _) | Just s <- T.stripPrefix "-- " b -> "-- " `T.isPrefixOf` a && not (T.null s) && T.all isHexDigit s
    _ -> False

writeIfNew :: FilePath -> String -> IO Bool
writeIfNew f s = do
  old <- try (T.readFile f) :: IO (Either IOException Text)
  let t = T.pack s
  let new = either (const True) (/= t) old
  when new $ createDirectoryIfMissing True (takeDirectory f) >> T.writeFile f t
  pure new

-- | run: GHC, which lynh dev keeps from one time to the next
build :: Home -> Mode -> App -> Job -> (Job -> IO (Bool, [Message])) -> IO Built
build h mode app job run
  | not (null app.errors) = pure (Built app.errors Nothing JNull)
  | otherwise = do
      begun <- getCurrentTime
      let out = outOf mode app.config
          info = Info { comps = Map.fromList [ ((m.name, f.name), needsGuard f) | m <- app.modules, f <- m.funs, isComponent f ]
                      , rpcs = Map.fromList [ ((m.name, f.name), length f.paramTypes) | m <- app.modules, f <- m.funs, isRpc f ]
                      , handlers = Map.fromList [ ((m.name, f.name), length f.paramTypes) | m <- app.modules, f <- m.funs, "Handler" `isPrefixOf` f.result ] }
          sources = [ (job.srcDir </> modPath m.name, m.generated ++ "-- " ++ stamp ++ "\n") | m <- app.modules ]
          stamp = hashOf (toolVersion ++ show (Map.toList info.comps, info.rpcs, info.handlers))
      old <- listAll job.srcDir
      forM_ (filter (`notElem` map fst sources) old) $ \f -> unless (takeFileName f == "Main.hs") $ do { ours <- madeHere f; when ours (removeFile f) }
      changed <- forM sources $ \(f, s) -> writeIfNew f (s ++ "-- " ++ show h.made ++ "\n")
      _ <- writeIfNew (job.srcDir </> "Main.hs") (mainModule app)
      createDirectoryIfMissing True out
      mainC <- compileMain h out
      case mainC of
        Just e -> pure (Built [Err "" 1 1 "CC" e] Nothing JNull)
        Nothing -> do
          (ok, ms) <- run job { targets = [job.srcDir </> "Main.hs"] ++ map fst sources, jobInfo = Just info }
          let errs = withoutEchoes [ Err (relTo job.srcDir m.msgFile) m.msgLine m.msgCol "HASKELL" (elsewhere app (relTo job.srcDir m.msgFile) m.msgText) | m <- plainMessages (filter (.msgError) ms) ]
              silent = [ Err "" 1 1 "HASKELL" (unlines ("GHC stopped without a mistake that it names." : map (.msgText) ms)) | not ok, null errs ]
          if not ok || not (null errs) then pure (Built (map coded errs ++ silent) Nothing JNull) else do
            parts <- forM app.modules (\m -> (,) m <$> readParts job.jsDir m.name)
            names <- runtimeNames h.dir
            let (js, jsErrs) = browserCode names parts
            if not (null jsErrs) then pure (Built jsErrs Nothing JNull) else do
              now <- getCurrentTime
              let man0 = manifestOf mode app js
                  took = JObject [ ("durationMs", JInt (round (diffUTCTime now begun * 1000))), ("compiledFiles", JInt (toInteger (length (filter id changed)))), ("totalFiles", JInt (toInteger (length sources)))
                                 , ("time", JText (T.pack (formatTime defaultTimeLocale "%H:%M:%S" now))), ("timestamp", JInt (floor (utcTimeToPOSIXSeconds now))) ]
                  man = case man0 of { JObject l | mode == Dev -> JObject (("compile", took) : l); j -> j }
              T.writeFile (out </> "app.json.new") (T.decodeUtf8 (encode man))
              pure (Built [] (Just job.output) man)
  where relTo d f = fromMaybe f (stripPrefix (d ++ "/") f)

-- | A field that isn't there leaves a type open in the same line; to say both helps nobody
withoutEchoes :: [Err] -> [Err]
withoutEchoes es = [ e | e <- es, not ("Ambiguous type variable" `isPrefixOf` e.message && or [ f.file == e.file && f.line == e.line && " has no field " `isInfixOf` f.message | f <- es ]) ]

-- | A name of another file that isn't imported: which import is missing
elsewhere :: App -> FilePath -> String -> String
elsewhere app here t
  | "ot in scope" `isInfixOf` takeWhile (/= '\n') t, m : _ <- [ m | m <- app.modules, m.rel /= here, name `elem` map (.name) m.funs ++ concat [ [x.name, x.constructor] | x <- m.datas ], not (null name) ] =
      name ++ " is in " ++ m.rel ++ ". Import it: import " ++ m.name
  | otherwise = t
  where
    name = case break (== '‘') l of
      (_, _ : r) -> takeWhile (/= '’') r
      _ -> takeWhile (\c -> isAlphaNum c || c `elem` ("_'" :: String)) (dropWhile isSpace (drop 1 (dropWhile (/= ':') l)))
    l = takeWhile (/= '\n') t

listAll :: FilePath -> IO [FilePath]
listAll d = do
  ok <- doesDirectoryExist d
  if not ok then pure [] else do
    ns <- listDirectory d
    concat <$> forM ns (\n -> do { sub <- doesDirectoryExist (d </> n); if sub then listAll (d </> n) else pure [d </> n | takeExtension n == ".hs"] })

modPath :: String -> FilePath
modPath m = map (\c -> if c == '.' then '/' else c) m ++ ".hs"

coded :: Err -> Err
coded e = case break (== ':') e.message of
  (c@(_ : _), ':' : t) | all isUpper c, not (null t) -> e { code = c, message = t }
  _ -> e

compileMain :: Home -> FilePath -> IO (Maybe String)
compileMain h out = do
  _ <- writeIfNew (out </> "main.c") (unlines
    [ "/* Starts the server; the app in it is Haskell */", "#include <stddef.h>"
    , "#include \"lyn_hs.h\""
    , "extern void hs_init_with_rtsopts(int *, char ***);", "extern void hs_init_ghc(int *, char ***, void *);"
    , "extern void lyn_app_start(void);", "extern char *lyn_app_call(const char *, const char *, const char *, size_t, int, int *);"
    , "static void start(void) {"
    , "    static char *words[] = {\"app\", \"+RTS\", \"-K64m\", \"--install-signal-handlers=no\", \"-N2\", \"-RTS\", NULL};"
    , "    int n = 6; char **v = words;", "    hs_init_with_rtsopts(&n, &v);", "    lyn_app_start();", "}"
    , "static const LynHsApp app = {start, lyn_app_call};"
    , "int main(int argc, char **argv) { lyn_hs_app = &app; return lyn_main(argc, argv); }" ])
  fresh <- (&&) <$> doesFileExist (out </> "main.o") <*> pure True
  newer <- if not fresh then pure True else (<) <$> getModificationTime (out </> "main.o") <*> getModificationTime (out </> "main.c")
  if not newer then pure Nothing else do
    (code, _, e) <- readProcessWithExitCode "cc" ["-O1", "-I" ++ (h.dir </> "host"), "-c", out </> "main.c", "-o", out </> "main.o"] ""
    pure (if show code == "ExitSuccess" then Nothing else Just ("The C compiler failed: " ++ e))

-- | The table of what the server may call
mainModule :: App -> String
mainModule app = unlines $
  [ "module Main where", "import Foreign.C", "import Foreign.Ptr", "import Lyn.Run" ]
  ++ [ "import qualified " ++ m.name | m <- app.modules ]
  ++ [ "foreign export ccall lyn_app_start :: IO ()", "foreign export ccall lyn_app_call :: CString -> CString -> CString -> CSize -> CInt -> Ptr CInt -> IO CString"
     , "lyn_app_call :: CString -> CString -> CString -> CSize -> CInt -> Ptr CInt -> IO CString", "lyn_app_call = callApp", "main :: IO ()", "main = pure ()"
     , "lyn_app_start :: IO ()", "lyn_app_start = startApp (App cs fs)", "  where"
     , "    cs = [" ++ intercalate ", " comps ++ "]", "    fs = [" ++ intercalate ", " fns ++ "]" ]
  where
    comps = [ entry m f "comp" [ if n == "children" && t == "Html" then "(slot a)" else "(param " ++ show n ++ " a)" | (n, t) <- zip (f.params ++ repeat "") f.paramTypes ] | (m, f) <- pagesOf app ]
    fns = [ entry m f "fn" [ "(arg " ++ show i ++ " " ++ show (if null n then "value " ++ show (i + 1) else n) ++ " a)" | (i, (n, _)) <- zip [0 :: Int ..] (zip (f.params ++ repeat "") f.paramTypes) ]
          | m <- app.modules, f <- m.funs, not (isComponent f), any (`hasAnn` f) ["Rpc", "Job", "Schedule", "Route", "Init", "Admin"] ]
    entry m f k as = "(" ++ show (qualified m f) ++ ", " ++ k ++ " (\\a -> " ++ unwords (qualified m f : as) ++ "))"

pagesOf :: App -> [(Module, Fun)]
pagesOf app = nubBy (\(a, f) (b, g) -> qualified a f == qualified b g) ([ (m, f) | (_, m, f) <- app.routes ] ++ maybeToList app.layout ++ maybeToList app.notFound)

needsGuard :: Fun -> Bool
needsGuard f = any (`hasAnn` f) ["Auth", "Permission"]

-- ------------------------------------------------------------------------------------------------ the browser's code

browserCode :: Set.Set String -> [(Module, ([Def], [Part]))] -> (Map String (String, Set.Set String), [Err])
browserCode names mods = (Map.fromList [ (c, js) | (c, Right js) <- all' ], concat [ e | (_, Left e) <- all' ])
  where
    defs = Map.fromList [ (d.defKey, (m, d)) | (m, (ds, _)) <- mods, d <- ds ]
    byComp = Map.toList (Map.fromListWith (flip (++)) [ (p.partOf, [(m, p)]) | (m, (_, ps)) <- mods, p <- ps ])
    all' = [ (c, component c ps) | (c, ps) <- byComp ]
    component c ps =
      let start = [ (r, m, at, []) | (m, p) <- ps, (r, at) <- p.partRefs ]
          (needed, errs) = reach Map.empty [] start
          code = concat
            [ "(function(){\"use strict\";var H=__lynh;\n", concat [ "var " ++ k ++ "=" ++ (snd (defs Map.! k)).defCode ++ ";\n" | k <- needed ]
            , "__lyn.register(" ++ jsString c ++ ",{nav:true"
            , list' ",\ncontext:{" "}" [ jsString v ++ ":" ++ jsString (drop 1 k) | (_, p) <- ps, p.partKind == "context", (v, k) <- [break (== '\t') p.partName] ]
            , list' ",\nattrs:[" "]" [ "{el:" ++ show p.partNumber ++ ",attr:" ++ jsString p.partName ++ ",fn:function($s,$p){" ++ p.partCode ++ "}}" | (_, p) <- ps, p.partKind == "bound" ]
            , list' ",\nevents:[" "]" [ "{el:" ++ show p.partNumber ++ ",event:" ++ jsString p.partName ++ ",fn:function($s,$p,$e){" ++ p.partCode ++ "}}" | (_, p) <- ps, p.partKind == "on" ]
            , list' ",\nblocks:{" "}" [ "\"" ++ show p.partNumber ++ "\":function($s,$p){" ++ p.partCode ++ "}" | (_, p) <- ps, p.partKind == "block" ]
            , "});\n})();\n" ]
          uses = Set.fromList ([ "blocks" | (_, p) <- ps, p.partKind == "block" ] ++ [ "server" | "L$callAs" `isInfixOf` code ] ++ [ "components" | "L$component" `isInfixOf` code ] ++ [ "context" | "L$contextAt" `isInfixOf` code ] ++ [ k | (_, p) <- ps, k <- ["context", "live"], p.partKind == k ])
      in if null errs then Right (code, uses) else Left (nub errs)
    list' a b xs = if null xs then "" else a ++ intercalate ",\n" xs ++ b
    -- everything it needs, and what isn't in the browser: the place is where the component's file names it
    reach seen errs [] = (Map.keys seen, reverse errs)
    reach seen errs ((r, m, at, via) : q)
      | r `Map.member` seen || r `Set.member` names = reach seen errs q
      | isRuntime r || r `Map.notMember` defs = reach (if isRuntime r then seen else seen) (missing r m at via : errs) q
      | otherwise = let (_, d) = defs Map.! r
                        next = [ (r2, if null via then m else m, if null via then at else at, via ++ [r]) | (r2, _) <- d.defRefs ]
                    in reach (Map.insert r () seen) errs (next ++ q)
    missing r m (l, c) via =
      let name = plainName r
          chain = map (reverse . takeWhile (/= '$') . reverse) via
          server = "L$" `isPrefixOf` r || "X$" `isPrefixOf` r || r `elem` ["B$readFile", "B$writeFile", "B$newIORef", "B$readIORef", "B$putStrLn", "B$print", "B$getLine", "B$throwIO"]
          through = case chain of { [] -> name; f : _ -> f ++ " (it uses " ++ name ++ ")" }
      in Err m.rel l c "BROWSER" (if server then through ++ " works on the server, and this runs in the browser. Call a function with -- @Rpc, or fetch the value before the markup"
                                    else through ++ " doesn't work in the browser yet. Work it out on the server, or write it with what Prelude, Data.List, Data.Maybe, Data.Char, Data.Text, Data.Map and Data.Set have")
    plainName r = let n = drop 2 r in unmangle (if "list_" `isPrefixOf` n then drop 5 n else n)
    unmangle s = case s of
      '$' : r | (h, '_' : r') <- span isHexDigit r, not (null h), length h < 6 -> chr (fst (head (readHex' h))) : unmangle r'
              | 'q' : r' <- r -> '\'' : unmangle r'
              | 'f' : r' <- r -> "the instance " ++ r'
              | otherwise -> '.' : unmangle r
      c : r -> c : unmangle r
      [] -> []
    readHex' h = [(foldl' (\a c -> a * 16 + digitToInt c) 0 h, "" :: String)]

-- ------------------------------------------------------------------------------------------------ app.json

manifestOf :: Mode -> App -> Map String (String, Set.Set String) -> Json
manifestOf mode app js = JObject
  [ ("lyn", str ("lynh " ++ toolVersion)), ("version", str version), ("built", JBool (mode == Release))
  , ("routes", JList [ obj [("path", str p), ("component", str (qualified m f)), ("file", str m.rel)] | (p, m, f) <- app.routes ])
  , ("layout", str (maybe "" (uncurry qualified) app.layout)), ("notfound", str (maybe "" (uncurry qualified) app.notFound))
  , ("files", JList (map file app.modules)) ]
  where
    version = hashOf (concat [ m.generated | m <- app.modules ] ++ show js)
    str = JText . T.pack
    obj = JObject
    abs' m = app.config.root </> m.rel
    file m = obj
      [ ("components", JList [ component m f | f <- m.funs, isComponent f ])
      , ("functions", JList [ function m f | f <- m.funs, not (isComponent f), any (`hasAnn` f) ["Rpc", "Admin", "Job", "Schedule", "Init"] ])
      , ("endpoints", JList [ obj (common m f ++ [("method", me), ("path", pa), ("fn", str (qualified m f)), ("params", params f)]) | f <- m.funs, [me, pa] <- [annArgs "Route" f] ])
      , ("inits", JList [ obj (common m f) | f <- m.funs, hasAnn "Init" f ])
      , ("jobs", JList [ obj (common m f ++ [("type", t), ("fn", str (qualified m f))]) | f <- m.funs, t : _ <- [annArgs "Job" f] ])
      , ("scheduled", JList [ obj (common m f ++ [("cron", t), ("fn", str (qualified m f))]) | f <- m.funs, t : _ <- [annArgs "Schedule" f] ])
      , ("permissions", JList [ obj [("key", k), ("label", named "label" a (JText (last' k))), ("group", named "group" a (str "General")), ("description", named "description" a (str f.doc)), ("file", str (abs' m)), ("line", num f.pos.line)] | f <- m.funs, Just a <- [ann "Permission" f], k : _ <- [a.args], any ((`elem` ["label", "group", "description"]) . fst) a.named ]), ("admin", JList [ adminOf m f a | f <- m.funs, Just a <- [ann "Admin" f] ])
      , ("permissionUses", JList [ obj [("key", k), ("kind", str "function_attr"), ("tag", str "-- @Permission"), ("component", str f.name), ("file", str (abs' m)), ("line", num f.pos.line)] | f <- m.funs, k : _ <- [annArgs "Permission" f] ] `plus` [ obj [("key", str k), ("kind", str "function_call"), ("tag", str how), ("component", str (maybe "" (.name) (ownerOf m at))), ("file", str (abs' m)), ("line", num at.line)] | (how, k, at) <- permissionCalls m.toks ])
      , ("file", str m.rel), ("module", str m.name) ]
    plus (JList a) b = JList (a ++ b)
    plus j _ = j
    named k a d = fromMaybe d (lookup k a.named)
    last' = \case { JText t -> t; _ -> "" }
    num :: Int -> Json
    num = JInt . toInteger
    common m f = [("name", str (qualified m f)), ("short", str f.name), ("sym", str (qualified m f)), ("file", str m.rel), ("line", num f.pos.line), ("doc", str f.doc), ("annotations", annsOf f)]
    annsOf f = obj [ (T.pack a.name, obj (("_args", JList a.args) : [ (T.pack k, v) | (k, v) <- a.named ])) | a <- f.anns ]
    component m f = obj (common m f ++ case Map.lookup (qualified m f) js of
      Nothing -> [("is_reactive", JBool False), ("js", str ""), ("needs_blocks", JBool False), ("needs_context", JBool False), ("needs_server", JBool False), ("needs_live", JBool False)]
      Just (code, uses) -> [("is_reactive", JBool True), ("js", str code), ("needs_blocks", JBool ("blocks" `Set.member` uses)), ("needs_components", JBool ("components" `Set.member` uses)), ("needs_context", JBool ("context" `Set.member` uses)), ("needs_server", JBool ("server" `Set.member` uses)), ("needs_live", JBool ("live" `Set.member` uses))])
    function m f = obj (common m f ++ [("wire", str (qualified m f)), ("browser", JBool (isRpc f)), ("signature", str (f.name ++ maybe "" (" :: " ++) f.typeText)), ("params", params f), ("takesAll", JBool False)
                                      , ("callers", JList [ str c | (c, (code, _)) <- Map.toList js, show (qualified m f) `isInfixOf` code ])])
    params f = JList [ obj ([("name", str (if null n then "value " ++ show i else n)), ("type", str (typeOf t)), ("optional", JBool ("Maybe " `isPrefixOf` t))] ++ [("nullable", JBool True) | "Maybe " `isPrefixOf` t]) | (i, n, t) <- zip3 [1 :: Int ..] (f.params ++ repeat "") f.paramTypes ]
    typeOf t = case fromMaybe t (stripPrefix "Maybe " t) of { "Int" -> "int"; "Integer" -> "int"; "Int64" -> "int"; "Double" -> "float"; "Text" -> "string"; "String" -> "string"; "Bool" -> "bool"; _ -> "any" }
    adminOf m f a =
      let get k d = fromMaybe (str d) (lookup k a.named)
          title = case lookup "title" a.named of { Just t -> t; Nothing -> str (words' f.name) }
          (method, path) = case annArgs "Route" f of { [x, y] -> ([("method", x)], [("path", y)]); _ -> ([("method", str "POST")], []) }
      in obj (common m f ++ [("fn", str (qualified m f)), ("group", get "group" "General"), ("label", title), ("title", title), ("description", get "description" f.doc), ("renderer", get "type" "form"), ("type", get "type" "form"), ("icon", get "icon" "")
                            , ("order", fromMaybe (num 100) (lookup "order" a.named)), ("danger", fromMaybe (JBool False) (lookup "danger" a.named)), ("kind", str (if hasAnn "Route" f then "endpoint" else if hasAnn "Rpc" f then "rpc" else "admin_rpc")), ("params", params f)] ++ method ++ path)
    words' = \case { c : r -> toUpper c : concatMap (\x -> if isUpper x then [' ', toLower x] else [x]) r; [] -> [] }

errJson :: Config -> Err -> Json
errJson c e = JObject [("file", JText (T.pack (if null e.file then "" else c.root </> e.file))), ("rel", JText (T.pack e.file)), ("line", JInt (toInteger e.line)), ("col", JInt (toInteger e.col)), ("code", JText (T.pack e.code)), ("message", JText (T.pack e.message))]
