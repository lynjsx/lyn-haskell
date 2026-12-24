-- | An app: its files, what stands in them, and the Haskell that is made of each.
module Compiler.Project
  ( Config (..), Module (..), Fun (..), Ann (..), Data (..), Source (..), App (..), Err (..), Wire (..)
  , readConfig, configOf, readApp, readNames, analyse, isComponent, annArgs, annSpecs, hasAnn, ann, exts, nearest, qualified, moduleNameOf, preludeImports, guarded, isRpc
  ) where

import Compiler.Front hiding (body)
import Compiler.Front qualified as F
import Control.Exception (IOException, try)
import Control.Monad
import Data.Char
import Data.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Lyn.Json
import System.Directory
import System.FilePath

-- | lyn.json, as far as the compiler needs it (the server reads the rest: host/lyn_project.c)
data Config = Config { root, cache, components, publicDir, migrations, extension :: FilePath, pages :: Maybe FilePath, sources :: [FilePath], json :: Json, port :: Int }

data Err = Err { file :: FilePath, line, col :: Int, code, message :: String } deriving (Eq, Show)
data Source = Source { rel :: FilePath, content :: String }

data Ann = Ann { name :: String, args :: [Json], named :: [(String, Json)], pos :: Pos } deriving Show
data Fun = Fun
  { name :: String, pos :: Pos, typeText :: Maybe String, context :: String, paramTypes, params :: [String], result :: String
  , anns :: [Ann], doc :: String, texts :: [String] }
data Data = Data { name :: String, pos :: Pos, vars :: [String], fields :: [(String, String)], constructor :: String, derives :: String, plain :: Bool }

data Module = Module { rel :: FilePath, name :: String, funs :: [Fun], datas :: [Data], generated :: String, uses :: [String], imports :: [String], toks :: [Tok], places :: [TagUse] }

data App = App { config :: Config, modules :: [Module], errors :: [Err], routes :: [(String, Module, Fun)], layout, notFound :: Maybe (Module, Fun) }

data Wire = Wire

key :: String -> Json -> Maybe Json
key k = field (T.pack k)

exts :: [String]
exts = [".lynh", ".lhas"]

readConfig :: FilePath -> IO (Either Err Config)
readConfig dir0 = do
  dir <- canonicalizePath dir0
  r <- try (T.readFile (dir </> "lyn.json")) :: IO (Either IOException T.Text)
  pure $ case r of
    Left _ -> Right (configOf dir (JObject []))
    Right t -> case decode (fromMaybe t (T.stripPrefix (T.pack "\xFEFF") t)) of
      Right j@(JObject _) -> Right (configOf dir j)
      Right _ -> Left (Err "lyn.json" 1 1 "CONFIG" "lyn.json must hold an object {...}")
      Left e -> Left (Err "lyn.json" 1 1 "CONFIG" ("lyn.json can't be read: " ++ T.unpack e))

configOf :: FilePath -> Json -> Config
configOf dir j =
      let str k d = case key k j of { Just (JText t) | not (T.null t) -> T.unpack t; _ -> d }
          at p = if isAbsolute p then p else normalise (dir </> p)
      in Config
        { root = dir, cache = at (str "cache" ".lyn-cache"), components = str "components" "ui/components", publicDir = at (str "public" "public")
        , migrations = at (str "migrations" "database/migrations")
        , extension = let e = str "extension" "lynh" in if '.' : e `elem` exts then e else "lynh"
        , pages = case key "pages" j of { Just (JBool False) -> Nothing; _ -> Just (str "pages" "ui/pages") }
        , sources = case key "sources" j of { Just (JList l) | not (null l) -> [T.unpack t | JText t <- l]; _ -> ["."] }
        , json = j, port = case key "port" j of { Just (JInt n) -> fromInteger n; _ -> 8080 } }

-- | Every source file once, sorted
readApp :: Config -> IO [Source]
readApp c = readNames c >>= mapM (\s -> do
  t <- T.readFile (c.root </> s.rel)
  pure s { content = T.unpack (fromMaybe t (T.stripPrefix (T.pack "\xFEFF") t)) })

-- | The same without what stands in them
readNames :: Config -> IO [Source]
readNames c = do
  found <- concat <$> mapM (walk (0 :: Int)) (c.sources ++ maybeToList c.pages ++ [c.components])
  pure [ Source f "" | f <- nub (sort (map normalise found)) ]
  where
    walk depth d = do
      let full = c.root </> d
      isDir <- doesDirectoryExist full
      if not isDir || depth > 12 then do
        isFile <- doesFileExist full
        pure [d | isFile, takeExtension d `elem` exts]
      else do
        names <- sort <$> listDirectory full
        concat <$> forM names (\n -> let p = if d == "." then n else d </> n in do
          sub <- doesDirectoryExist (c.root </> p)
          if sub then if "." `isPrefixOf` n || n `elem` ["node_modules", "dist-newstyle", "build"] then pure [] else walk (depth + 1) p
            else pure [p | takeExtension n `elem` exts, takeBaseName n /= "", not ("." `isPrefixOf` n)])

-- | ui/pages/index.lynh -> Ui.Pages.Index, size_check.lynh -> SizeCheck
moduleNameOf :: FilePath -> String
moduleNameOf f = intercalate "." (map part (splitDirectories (dropExtension f)))
  where part s = case map fix s of { c : r | isAlpha c -> camel (toUpper c : r); r -> 'P' : camel r }
        fix c = if isAlphaNum c || c `elem` "_'-" then c else '_'
        camel = \case { '-' : c : r -> toUpper c : camel r; "-" -> ""; '_' : c : r | isAlphaNum c -> toUpper c : camel r; c : r -> c : camel r; [] -> [] }

hasAnn :: String -> Fun -> Bool
hasAnn n f = isJust (ann n f)
ann :: String -> Fun -> Maybe Ann
ann n f = find (\a -> a.name == n) f.anns
annArgs :: String -> Fun -> [Json]
annArgs n f = maybe [] (.args) (ann n f)

isComponent :: Fun -> Bool
isComponent f = f.result `elem` ["Component", "Server Html"]

guarded, isRpc :: Fun -> Bool
guarded f = any (`hasAnn` f) ["Public", "Auth", "Permission"]
isRpc f = hasAnn "Rpc" f && not (isComponent f)

qualified :: Module -> Fun -> String
qualified m f = m.name ++ "." ++ f.name

-- ------------------------------------------------------------------------------------------------ reading one file

data Head = Head { hname :: Maybe String, headEnd :: Pos, hanns :: [Ann] }

scan :: Source -> [Tok] -> (Head, [Fun], [Data], [String], [Err])
scan src ts = (Head modName end [], funs, datas, imported, errs)
  where
    real = filter (\t -> t.kind /= KComment && t.kind /= KPragma) ts
    (modName, end) = case real of
      Tok { text = "module" } : n : r | Just w <- find (\t -> t.text == "where") r -> (Just n.text, let Pos l c = w.pos in Pos l (c + 5))
      _ -> (Nothing, Pos 0 0)
    body = [t | t <- ts, t.pos >= end]
    groups = split [] body
    -- a declaration begins at the left edge; the comments right above belong to it
    split acc = \case
      [] -> [reverse acc | not (null acc)]
      t : r | edge t && not (null (filter real1 acc)) && real1 t -> let (own, before) = spanEnd (not . real1) acc in reverse before : split (t : own) r
            | otherwise -> split (t : acc) r
    spanEnd p xs = (takeWhile p xs, dropWhile p xs)
    real1 t = t.kind /= KComment && t.kind /= KPragma
    edge (Tok (Pos _ c) _ _) = c == 1
    decls = [(filter (not . real1) g, filter real1 g) | g <- groups]
    imported = [m.text | (_, Tok { text = "import" } : r) <- decls, m : _ <- [filter (\t -> t.text `notElem` ["qualified", "safe"]) r]]
    sigs = [ (n, cs, drop 1 r, t.pos) | (cs, t : r0) <- decls, t.kind == KName, (ns, r) <- [names (t : r0)], n <- ns, take 1 (map (.text) r) == ["::"]]
    names = \case
      a : Tok { text = "," } : r | a.kind == KName -> let (ns, r') = names r in (a.text : ns, r')
      a : r | a.kind == KName -> ([a.text], r)
      r -> ([], r)
    defs = [ (t.text, cs, r, t.pos) | (cs, t : r) <- decls, t.kind == KName, all isPlainName t.text, take 1 (map (.text) r) /= ["::"], take 1 (map (.text) r) /= [","] ]
    isPlainName c = nameChar' c
    nameChar' c = isAlphaNum c || c == '_' || c == '\''
    (funs, errs) = let rs = map fun (nubBy (\(a, _, _, _) (b, _, _, _) -> a == b) defs) in (map fst rs, concatMap snd rs)
    fun (n, cs, r, p) =
      let sig = find (\(m, _, _, _) -> m == n) sigs
          (cs', ty, sp) = case sig of { Just (_, c, t, q) -> (c ++ cs, Just t, q); Nothing -> (cs, Nothing, p) }
          (as, es) = annotations src cs'
          (ctx, parts) = maybe ("", []) typeParts ty
          eq = takeWhile (\t -> t.text `notElem` ["=", "|"]) r
          whole = concat [r' | (m, _, r', _) <- defs, m == n]
      in ( Fun { name = n, pos = sp, typeText = render <$> ty, context = ctx, paramTypes = if null parts then [] else init parts, result = if null parts then "" else last parts
               , params = paramNames eq, anns = as, doc = docOf cs', texts = [t.text | t <- whole, t.kind == KText] }
         , es )
    paramNames = \case
      t : r | t.kind == KName || t.text == "_" -> t.text : paramNames r
            | t.kind == KOpen -> "" : paramNames (closing (1 :: Int) r)
            | t.text `elem` ["~", "!"] -> paramNames r
            | t.kind `elem` [KNumber, KText] -> "" : paramNames r
      _ : r -> paramNames r
      [] -> []
    closing 0 r = r
    closing d (t : r) | t.kind == KOpen = closing (d + 1) r
                      | t.kind == KClose = closing (d - 1) r
                      | otherwise = closing d r
    closing _ [] = []
    datas = [ d | (_, t : r) <- decls, t.text `elem` ["data", "newtype"], Just d <- [dataOf t r] ]
    dataOf t r =
      let (hd, rest) = break (\x -> x.text `elem` ["=", "where", "deriving"]) r
          hd' = case break (\x -> x.text == "=>") hd of { (_, _ : h) -> h; _ -> hd }
          (cons, der) = break (\x -> x.text == "deriving") (drop 1 rest)
          isPlain = take 1 (map (.text) rest) == ["="] && all (\x -> x.text `notElem` ["->", "forall", "IO", "Html", "Server", "Handler", "Component", "State", "=>", "Event"]) cons
      in case hd' of
        n : vs -> Just Data { name = n.text, pos = t.pos, vars = [v.text | v <- vs, v.kind == KName, isLower (head' v.text)], fields = fieldsOf cons, constructor = maybe n.text (.text) (listToMaybe cons)
                            , derives = render der, plain = isPlain && all (\v -> v.kind == KName) vs }
        [] -> Nothing
    head' = \case { c : _ -> c; _ -> ' ' }
    fieldsOf cons = case break (\x -> x.text == "{") cons of
      (_, _ : r) -> concatMap one (splitOn "," (takeWhile (\x -> x.text /= "}") r))
      _ -> []
      where one g = case break (\x -> x.text == "::") g of
              (ns, _ : t) -> [(n.text, render t) | n <- ns, n.kind == KName]
              (ns, []) -> [(n.text, "") | n <- ns, n.kind == KName]

splitOn :: String -> [Tok] -> [[Tok]]
splitOn sep = go (0 :: Int) []
  where go d acc = \case
          t : r | d == 0, t.text == sep -> reverse acc : go d [] r
                | t.kind == KOpen -> go (d + 1) (t : acc) r
                | t.kind == KClose -> go (d - 1) (t : acc) r
                | otherwise -> go d (t : acc) r
          [] -> [reverse acc | not (null acc)]

-- | Types as text with one blank between the words
render :: [Tok] -> String
render = unspace . unwords . map (.text)
  where unspace = \case
          a : ' ' : r | a `elem` "([" -> unspace (a : r)
          ' ' : b : r | b `elem` ")]," -> unspace (b : r)
          c : r -> c : unspace r
          [] -> []

typeParts :: [Tok] -> (String, [String])
typeParts ts0 =
  let ts1 = case ts0 of { Tok { text = "forall" } : r -> drop 1 (dropWhile (\t -> t.text /= ".") r); _ -> ts0 }
      (ctx, ts2) = case splitOn "=>" ts1 of { [a, b] -> (render a, b); _ -> ("", ts1) }
  in (ctx, map render (splitOn "->" ts2))

docOf :: [Tok] -> String
docOf cs = case [t | c <- cs, c.kind == KComment, let t = dropWhile (\x -> x `elem` "-|{ ") c.text, take 1 t /= "@", not (null t)] of
  [] -> ""
  l -> let t = trim (takeWhile (/= '\n') (last' l)) in if "-}" `isSuffixOf` t then trim (take (length t - 2) t) else t
  where last' = foldl (\_ x -> x) ""

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

-- ------------------------------------------------------------------------------------------------ annotations

data On = OnComp | OnFun | OnBoth deriving Eq
annSpecs :: [(String, On, Int, Int, String)]
annSpecs =
  [ ("Page", OnComp, 1, 1, "-- @Page \"/products/{sku}\""), ("Layout", OnComp, 0, 0, "-- @Layout"), ("NoLayout", OnComp, 0, 0, "-- @NoLayout"), ("NotFound", OnComp, 0, 0, "-- @NotFound")
  , ("Public", OnBoth, 0, 0, "-- @Public"), ("Auth", OnBoth, 0, 16, "-- @Auth or -- @Auth \"admin\""), ("Permission", OnBoth, 1, 1, "-- @Permission \"loans.approve\""), ("RateLimit", OnBoth, 2, 2, "-- @RateLimit 10 60 (10 times in 60 seconds)")
  , ("Rpc", OnFun, 0, 1, "-- @Rpc"), ("Admin", OnFun, 0, 0, "-- @Admin title=\"Members\" type=\"table\" group=\"People\""), ("Schedule", OnFun, 1, 1, "-- @Schedule \"30 8 * * 1-5\"")
  , ("Job", OnFun, 1, 1, "-- @Job \"send_digest\""), ("Route", OnFun, 2, 2, "-- @Route GET \"/api/health\""), ("Init", OnFun, 0, 0, "-- @Init") ]

annotations :: Source -> [Tok] -> ([Ann], [Err])
annotations src cs = foldr step ([], []) [c | c <- cs, c.kind == KComment, "--" `isPrefixOf` c.text]
  where
    step c (as, es) = case dropWhile (`elem` "- ") c.text of
      '@' : r | (n@(u : _), rest) <- span isAlphaNum r, isUpper u -> case lookupSpec n of
        Just (_, _, lo, hi, ex) -> case values rest of
          Left e -> (as, err c ("@" ++ n ++ ": " ++ e ++ ". Example: " ++ ex) : es)
          Right (vs, ks)
            | length vs < lo || length vs > hi -> (as, err c ("@" ++ n ++ " takes " ++ (if lo == hi then show lo else show lo ++ " to " ++ show hi) ++ (if hi == 1 then " value" else " values") ++ ". Example: " ++ ex) : es)
            | n == "RateLimit", not (all (\case { JInt i -> i > 0; _ -> False }) vs) -> (as, err c ("@RateLimit takes two whole numbers above 0. Example: " ++ ex) : es)
            | n `elem` ["Page", "Route"], Just (JText p) <- listToMaybe (reverse vs), T.take 1 p /= T.pack "/" -> (as, err c ("An address begins with /. Example: " ++ ex) : es)
            | n `elem` ["Auth", "Permission", "Job", "Page", "Rpc", "Schedule"], not (all isText vs) -> (as, err c ("@" ++ n ++ " takes a text in quotes. Example: " ++ ex) : es)
            | Just (JText t) <- lookup "fields" ks -> case decode t of
                Right o@(JObject l) | all (\case { (_, JObject _) -> True; _ -> False }) l -> (Ann n vs (("fields", o) : filter ((/= "fields") . fst) ks) c.pos : as, es)
                _ -> (as, err c "fields= takes JSON with an object for each field. Example: fields='{\"q\": {\"label\": \"Search\"}}'" : es)
            | otherwise -> (Ann n vs ks c.pos : as, es)
        Nothing -> (as, err c ("There is no @" ++ n ++ maybe "" (\x -> ". Did you mean @" ++ x ++ "?") (nearest n (map first annSpecs))) : es)
      _ -> (as, es)
    first (n, _, _, _, _) = n
    lookupSpec n = find ((== n) . first) annSpecs
    isText = \case { JText _ -> True; _ -> False }
    err c m = let Pos l k = c.pos in Err src.rel l k "ANNOTATION" m

-- | "/x" 5 GET title="Y"; brackets and commas may stand there too
values :: String -> Either String ([Json], [(String, Json)])
values = go [] []
  where
    go vs ks s = case dropWhile (\c -> isSpace c || c `elem` ",()") s of
      [] -> Right (reverse vs, reverse ks)
      '"' : r -> do { (t, r') <- text "" r; go (JText (T.pack t) : vs) ks r' }
      '-' : '-' : _ -> Right (reverse vs, reverse ks)
      c : _ | isDigit c -> let (d, r) = span isDigit s' in go (JInt (read d) : vs) ks r
            | isAlpha c -> let (n, r) = span (\x -> isAlphaNum x || x == '_') s' in case r of
                '=' : '\'' : r' | (t, _ : r2) <- break (== '\'') r' -> go vs ((n, JText (T.pack t)) : ks) r2 -- fields='{"q": 1}'
                '=' : '"' : r' -> do { (t, r2) <- text "" r'; go vs ((n, JText (T.pack t)) : ks) r2 }
                '=' : r' | (d@(_ : _), r2) <- span isDigit r' -> go vs ((n, JInt (read d)) : ks) r2
                         | (w, r2) <- span isAlpha r', w `elem` ["True", "true", "False", "false"] -> go vs ((n, JBool (w `elem` ["True", "true"])) : ks) r2
                '=' : _ -> Left (n ++ "= takes a text in quotes, a number, True or False")
                _ -> go (JText (T.pack n) : vs) ks r
            | otherwise -> Left ("I can't read " ++ take 20 s')
        where s' = dropWhile (\x -> isSpace x || x `elem` ",()") s
    text acc = \case { '"' : r -> Right (reverse acc, r); '\\' : c : r -> text (c : acc) r; c : r -> text (c : acc) r; [] -> Left "a text has no closing \"" }

-- | The name that was probably meant
nearest :: String -> [String] -> Maybe String
nearest w ws = case sortOn fst [(distance (map toLower w) (map toLower x), x) | x <- ws] of
  (d, x) : _ | d < (if length w <= 4 then 2 else 3) -> Just x
  _ -> Nothing

distance :: String -> String -> Int
distance a b = last (foldl' row [0 .. length b] a)
  where row prev c = scanl step (head prev + 1) (zip3 b prev (drop 1 prev))
          where step left (x, diag, up) = minimum [left + 1, up + 1, diag + fromEnum (x /= c)]

-- ------------------------------------------------------------------------------------------------ the whole app

-- | The modules that every file knows by a short name, unless it uses that name itself
preludeImports :: [(String, String)]
preludeImports = [("Data.Text", "T"), ("Data.Map.Strict", "Map"), ("Data.Set", "Set"), ("Lyn.Db", "Db"), ("Lyn.Auth", "Auth"), ("Lyn.Http", "Http"), ("Lyn.Queue", "Queue"), ("Lyn.Cache", "Cache"), ("Lyn.Mail", "Mail"), ("Lyn.Storage", "Storage"), ("Lyn.Live", "Live"), ("Lyn.Crypto", "Crypto"), ("Lyn.Page", "Page"), ("Lyn.Env", "Env")]

analyse :: Config -> [Source] -> App
analyse cfg srcs = App cfg mods (sortOn (\e -> (e.file, e.line, e.col)) allErrs) routes lay nf
  where
    -- once without knowing the components of other files, to find what there is
    first = [ (s, F.front (const (Right "()")) s.content) | s <- srcs ]
    scanned = [ (s, f, scan s f.toks) | (s, f) <- first ]
    modOf (s, _, (h, _, _, _, _)) = fromMaybe (moduleNameOf s.rel) h.hname
    known :: Map String [(String, FilePath, Fun, [Data])]
    known = Map.fromListWith (flip (++)) [ (upperFirst f.name, [(modOf x, s.rel, f, ds)]) | x@(s, _, (_, fs, ds, _, _)) <- scanned, f <- fs, isComponent f ]
    allData = concat [ ds | (_, _, (_, _, ds, _, _)) <- scanned ]
    upperFirst = \case { c : r -> toUpper c : r; [] -> [] }
    lowerFirst = \case { c : r -> toLower c : r; [] -> [] }

    results = map build scanned
    mods = map fst results
    allErrs = concatMap snd results ++ duplicates ++ pageErrs ++ circles

    build x@(s, f1, (h, fs, ds, imps, errs)) =
      let me = modOf x
          f2 = F.front (tagOf me) s.content
          perr p = Err s.rel p.at.line p.at.col p.code p.message
          uses = nub [ m | t <- f2.tags, Just ((m, _, _, _) : _) <- [Map.lookup t known], m /= me ]
          es = if null f1.problems then errs ++ map perr f2.problems ++ concatMap (check s) fs else map perr f1.problems
      in (Module s.rel me fs ds (generate s me h (map (.name) fs) uses imps ds f2) uses imps f2.toks f2.places, es)

    tagOf :: String -> TagUse -> Either Problem String
    tagOf me t = case Map.lookup t.tagName known of
      Nothing -> Left (Problem t.tagPos "COMPONENT" ("There is no component <" ++ t.tagName ++ ">" ++ maybe "" (\n -> ". Did you mean <" ++ n ++ ">?") (nearest t.tagName (Map.keys known))
                   ++ (if Map.null known || isNothing (nearest t.tagName (Map.keys known)) then ". It would be " ++ lowerFirst t.tagName ++ " :: Component" else "")))
      Just l@((_, a, _, _) : (_, b, _, _) : _) | length (nub [r | (_, r, _, _) <- l]) > 1, a /= b, all (\(m, _, _, _) -> m /= me) l ->
        Left (Problem t.tagPos "COMPONENT" ("<" ++ t.tagName ++ "> is in " ++ a ++ " and in " ++ b ++ ". Give one of them another name"))
      Just l -> let (m, _, f, _) = fromMaybe (head l) (find (\(m', _, _, _) -> m' == me) l)
                    fnName = if m == me then f.name else m ++ "." ++ f.name
                in (\as -> keyOf t ("(Lyn_.embed (" ++ unwords (fnName : as) ++ "))")) <$> arguments m me t f

    keyOf t h = maybe h (\(_, _, e) -> "(Lyn_.withKey (" ++ e ++ ") " ++ h ++ ")") (find (\(k, _, _) -> k == "key") t.given)

    arguments m me t f
      | [ty] <- f.paramTypes, Just d <- find (\d -> d.name == ty && not (null d.fields)) allData, all (`notElem` f.params) [k | (k, _, _) <- t.given], ty /= "Html" =
          let con = (if m == me then "" else m ++ ".") ++ d.constructor
          in (\as -> ["(" ++ con ++ " {" ++ intercalate ", " as ++ "})"]) <$> fill [(n, tyF) | (n, tyF) <- d.fields] (\n e -> (if m == me then "" else m ++ ".") ++ n ++ " = (" ++ e ++ ")")
      | otherwise = fill (zip (f.params ++ repeat "") f.paramTypes) (\_ e -> "(" ++ e ++ ")")
      where
        given = [(k, p, e) | (k, p, e) <- t.given, k /= "key"]
        -- trend="+2" is enough for a Maybe Text, and size={3} for a Maybe Int
        literal e = case dropWhile (`elem` " (") (unmarked e) of { '"' : r -> plainEnd r; r -> let w = trim (takeWhile (/= ')') r) in w `elem` ["True", "False"] || not (null w) && all (\c -> isDigit c || c == '.') w }
        unmarked = \case { '{' : '-' : r -> let end = \case { '-' : '}' : x -> x; _ : x -> end x; [] -> [] } in unmarked (end r); e -> e }
        plainEnd = \case { '\\' : _ : r -> plainEnd r; '"' : r -> all (`elem` " \n") r; _ : r -> plainEnd r; [] -> False }
        fill wanted put = do
          forM_ given $ \(k, p, _) -> when (k `notElem` map fst wanted) $
            Left (Problem p "PROPS" ("<" ++ t.tagName ++ "> knows no " ++ k ++ maybe (if null wanted then ": it takes nothing" else ". It takes " ++ intercalate ", " (map fst wanted)) (\n -> ". Did you mean " ++ n ++ "?") (nearest k (map fst wanted))))
          when (isJust t.inside && isNothing (lookup "children" wanted) && t.inside /= Just "(Lyn_.many [])") $
            Left (Problem t.tagPos "PROPS" ("<" ++ t.tagName ++ "> takes nothing between its tags: it would need a parameter children :: Html"))
          forM wanted $ \(n, ty) -> case find (\(k, _, _) -> k == n) given of
            Just (_, _, e) | "Maybe " `isPrefixOf` ty, literal e -> Right (put n ("Just " ++ e))
                           | ty == "Html", n /= "children" -> Right (put n ("Lyn_.hole (" ++ e ++ ")"))
                           | otherwise -> Right (put n e)
            Nothing | n == "children", Just k <- t.inside -> Right (put n k)
                    | n == "children" -> Right (put n "Lyn_.many []")
                    | "Maybe " `isPrefixOf` ty -> Right (put n "Nothing")
                    | otherwise -> Left (Problem t.tagPos "PROPS" ("<" ++ t.tagName ++ "> needs " ++ (if null n then "a value whose parameter has no name: name it in " ++ f.name else n ++ " :: " ++ ty)))

    -- ---- pages
    pagesDir = maybe "" (\p -> normalise p ++ "/") cfg.pages
    inPages m = not (null pagesDir) && pagesDir `isPrefixOf` m.rel
    comps m = [f | f <- m.funs, isComponent f]
    candidates = [ (m, f, inPages m && Just f.name == ((.name) <$> pageOf m)) | m <- mods, f <- comps m ]
    -- the page of a file: the component with the file's name, or the first one
    pageOf m = case [ f | f <- comps m, map toLower f.name == filter isAlphaNum (stem m) ] of
      f : _ -> Just f
      [] | any (hasAnn "Page") (comps m) -> Nothing
         | otherwise -> listToMaybe (comps m)
    stem m = map toLower (takeBaseName m.rel)
    isLayout (m, f, p) = hasAnn "Layout" f || f.name == "layout" || (p && stem m == "layout")
    isNotFound (m, f, p) = hasAnn "NotFound" f || f.name == "notFound" || (p && stem m `elem` ["notfound", "not_found", "not-found"])
    layouts = filter isLayout candidates
    notFounds = filter (\c -> not (isLayout c) && isNotFound c) candidates
    lay = (\(m, f, _) -> (m, f)) <$> listToMaybe layouts
    nf = (\(m, f, _) -> (m, f)) <$> listToMaybe notFounds
    routes = sortOn (\(p, _, _) -> (any (`elem` "[{") p, p)) (nubBy (\(a, _, _) (b, _, _) -> shape a == shape b) allRoutes)
    allRoutes = [ (r, m, f) | c@(m, f, p) <- candidates, not (isLayout c), not (isNotFound c), Just r <- [route m f p] ]
    route m f p = case annArgs "Page" f of
      JText t : _ -> Just (T.unpack t)
      _ | p -> Just (byFile (drop (length pagesDir) (dropExtension m.rel)))
      _ -> Nothing
    byFile f = case [ if take 1 d `elem` ["[", "{"] then "{" ++ filter (`notElem` "[]{}") d ++ "}" else map toLower d | d <- splitDirectories f, map toLower d /= "index" ] of
      [] -> "/"
      ds -> concatMap ('/' :) ds
    shape = \case { c : r | c `elem` "[{" -> '*' : shape (drop 1 (dropWhile (`notElem` "]}") r)); c : r -> c : shape r; [] -> [] }
    pageErrs =
      [ errAt m f "DUPLICATE" (qualified m0 f0 ++ " (" ++ m0.rel ++ ") already answers at " ++ p0)
      | (i, (p, m, f)) <- zip [0 :: Int ..] allRoutes, (p0, m0, f0) : _ <- [[x | x@(q, _, _) <- take i allRoutes, shape q == shape p]] ]
      ++ [ errAt m f "DUPLICATE" (qualified m0 f0 ++ " (" ++ m0.rel ++ ") and " ++ qualified m f ++ " are both the layout of this app. There can be one") | (m0, f0, _) : r <- [layouts], (m, f, _) <- r ]
      ++ [ errAt m f "DUPLICATE" (qualified m0 f0 ++ " (" ++ m0.rel ++ ") and " ++ qualified m f ++ " are both the page for wrong addresses of this app. There can be one") | (m0, f0, _) : r <- [notFounds], (m, f, _) <- r ]
      ++ [ errAt m f "PROPS" ("The page " ++ f.name ++ " needs " ++ (if null n then "a value without a name" else n) ++ ", and its address " ++ p ++ " has no {" ++ n ++ "}")
         | (p, m, f) <- routes, (n, ty) <- zip (f.params ++ repeat "") f.paramTypes, not (("{" ++ n ++ "}") `isInfixOf` p), not (("{..." ++ n ++ "}") `isInfixOf` p), not ("Maybe " `isPrefixOf` ty) ]
    errAt m f c t = Err m.rel f.pos.line f.pos.col c t

    -- ---- names
    duplicates =
      [ Err b.rel 1 1 "DUPLICATE" (a.rel ++ " and " ++ b.rel ++ " are the same module " ++ a.name ++ ". Give one of them another name") | (i, b) <- zip [0 :: Int ..] mods, a : _ <- [filter (\m -> m.name == b.name) (take i mods)] ]
      ++ concat [ dup (\f -> [T.unpack j | JText j : _ <- [annArgs "Job" f]]) (\j -> "the job \"" ++ j ++ "\"") ]
      ++ dup (\f -> [ T.unpack a ++ " " ++ T.unpack p | [JText a, JText p] <- [annArgs "Route" f]]) (\r -> "this address: " ++ r)
    dup key what = let l = [(k, m, f) | m <- mods, f <- m.funs, k <- key f] in
      [ errAt m f "DUPLICATE" (qualified m0 f0 ++ " already does " ++ what k) | (i, (k, m, f)) <- zip [0 :: Int ..] l, (_, m0, f0) : _ <- [filter (\(x, _, _) -> x == k) (take i l)] ]
    circles = [ Err m.rel 1 1 "MODULE" ("These files need each other in a circle, and Haskell has no such modules: " ++ intercalate ", " (map relOf c) ++ ". Put what both need into a file of its own")
              | m <- take 1 [m | m <- mods, reaches m.name m.name], let c = nub (path m.name m.name) ]
    deps = Map.fromList [ (m.name, m.uses ++ filter (`elem` map (.name) mods) m.imports) | m <- mods ]
    next n = fromMaybe [] (Map.lookup n deps)
    reaches from to = go [from] [] where { go [] _ = False; go (n : q) seen | to `elem` next n = True | otherwise = go (q ++ [x | x <- next n, x `notElem` seen, x `notElem` q]) (n : seen) }
    path from to = from : (case [n | n <- next from, n == to || reaches n to] of { n : _ | n /= to -> takeWhile (/= to) (path n to); _ -> [] })
    relOf n = maybe n (.rel) (find (\m -> m.name == n) mods)

    -- ---- rules for one function
    check s f = concat
      [ [ e a.pos "ANNOTATION" ("@" ++ a.name ++ " does nothing for " ++ f.name ++ (if isComponent f then ", which is a component" else ": it stands above a component (" ++ f.name ++ " :: Component)") ++ ". Example: " ++ ex)
        | a <- f.anns, Just (_, w, _, _, ex) <- [find (\(n, _, _, _, _) -> n == a.name) annSpecs], w /= OnBoth, (w == OnComp) /= isComponent f ]
      , [ e f.pos "GUARD" "@Public lets everybody in, and @Auth or @Permission doesn't. Take one of them away" | hasAnn "Public" f, hasAnn "Auth" f || hasAnn "Permission" f ]
      , [ e f.pos "GUARD" (f.name ++ " can be called from the browser. Say who may: -- @Public (everybody), -- @Auth (who is signed in) or -- @Permission \"...\"") | hasAnn "Rpc" f, not (guarded f) ]
      , [ e f.pos "SYNTAX" (f.name ++ " is called by the server, so it needs its type above it: " ++ f.name ++ " :: Int -> Server Text") | not (null [() | a <- f.anns, a.name `notElem` ["Page", "Layout", "NoLayout", "NotFound"]]), isNothing f.typeText ]
      , [ e f.pos "SYNTAX" (f.name ++ " is started by the server: it takes nothing, " ++ f.name ++ " :: Server ()") | hasAnn "Init" f || hasAnn "Schedule" f, not (null f.paramTypes) ]
      , [ e a.pos "ANNOTATION" (show (T.unpack t) ++ " isn't a time. It has five parts: minute, hour, day, month and day of the week (0 or 7 is Sunday), such as \"30 8 * * 1-5\"") | a <- f.anns, a.name == "Schedule", JText t : _ <- [a.args], not (isTime (T.unpack t)) ]
      , [ e f.pos "SYNTAX" ("A job takes the one value that Queue.push gave: " ++ f.name ++ " :: Text -> Server ()") | hasAnn "Job" f, length f.paramTypes > 1 ]
      , [ e f.pos "SYNTAX" (f.name ++ " answers with " ++ f.result ++ ". A function that the server calls ends with Server or IO: Server " ++ f.result) | not (isComponent f), isJust f.typeText
        , any (`hasAnn` f) ["Rpc", "Job", "Schedule", "Route", "Init", "Admin"], not (any (`isPrefixOf` f.result) ["Server ", "IO "]) ]
      , [ e a.pos "GUARD" ("@" ++ a.name ++ " does nothing for " ++ f.name ++ ", since nobody opens it by an address. Put it above the page and above the functions that give the data")
        | isComponent f, not (hasAnn "Page" f), not (pagesDir /= "" && pagesDir `isPrefixOf` s.rel), a <- f.anns, a.name `elem` ["Public", "RateLimit"] ]
      ] where e p c t = Err s.rel p.line p.col c t

-- | Is it written as cron writes a time? The same rules as in host/lyn_cron.c
isTime :: String -> Bool
isTime t = length fs == 5 && and (zipWith field [(0, 59), (0, 23), (1, 31), (1, 12), (0, 7)] fs)
  where
    fs = words t
    field limits f = all (part limits) (splitOn' ',' f)
    part (lo, hi) p = case splitOn' '/' p of
      [r] -> range r (\a -> a)
      [r, n] | Just step <- number n, step >= 1 -> range r (const hi)
      _ -> False
      where range "*" _ = True
            range r end = case map number (splitOn' '-' r) of
              [Just a] -> ok a (end a)
              [Just a, Just b] -> ok a b
              _ -> False
            ok a b = a >= lo && b <= hi && a <= (b :: Int)
    number n = if not (null n) && length n <= 4 && all (`elem` ['0' .. '9']) n then Just (read n) else Nothing
    splitOn' c x = case break (== c) x of { (a, _ : r) -> a : splitOn' c r; (a, []) -> [a] }

-- | The Haskell of one file: its own lines, with the imports that Lyn adds and the instances of its types
-- What the file defines itself hides what Lyn has under this name: reload, classes
generate :: Source -> String -> Head -> [String] -> [String] -> [String] -> [Data] -> F.Front -> String
generate s me h own uses imps ds f = concat
  [ pragmas, headText, "\n"
  , unlines (["import Lyn" ++ (if null own then "" else " hiding (" ++ intercalate ", " own ++ ")"), "import qualified Lyn.Internal as Lyn_"] ++ ["import qualified " ++ m ++ " as " ++ a | (m, a) <- preludeImports, not (ownAlias a)] ++ ["import qualified " ++ m | m <- uses])
  , "{-# LINE ", show restLine, " ", show s.rel, " #-}\n", replicate (restCol - 1) ' ', rest, "\n"
  , concatMap instances ds, "default (Int, Double, T.Text)\n" ]
  where
    body = f.body
    (pragmas, headText, restLine, restCol, rest) = case h.hname of
      Just _ -> let (a, b) = splitAtPos h.headEnd body in ("{-# LINE 1 " ++ show s.rel ++ " #-}\n" `after` a, "", h.headEnd.line, h.headEnd.col, b)
      Nothing -> let (ps, r, n) = leading body in (concatMap (++ "\n") ps, "module " ++ me ++ " where", n, 1, r)
    after l a = let (ps, r, n) = leading a in if null ps then l ++ a else unlines ps ++ "{-# LINE " ++ show n ++ " " ++ show s.rel ++ " #-}\n" ++ r
    leading t = go [] (1 :: Int) t
      where go ps n x | "{-# LANGUAGE" `isPrefixOf` x || "{-# OPTIONS_GHC" `isPrefixOf` x = let (l, r) = break (== '\n') x in go (l : ps) (n + 1) (drop 1 r)
                      | "\n" `isPrefixOf` x && not (null ps) = go ps (n + 1) (drop 1 x)
                      | otherwise = (reverse ps, x, n)
    ownAlias a = or [ True | t : u <- tails f.toks, t.text == "as", x : _ <- [u], x.text == a ] || a `elem` imps
    splitAtPos (Pos l c) t = let (a, b) = go l t in let (x, y) = splitAt (c - 1) b in (a ++ x, y)
      where go 1 x = ("", x)
            go n x = let (u, v) = break (== '\n') x in let (p, q) = go (n - 1) (drop 1 v) in (u ++ "\n" ++ p, q)
    instances d
      | not d.plain || "Wire" `isInfixOf` d.derives = ""
      | otherwise = let ty = unwords (d.name : d.vars)
                        t = if null d.vars then ty else "(" ++ ty ++ ")"
                        ctx = if null d.vars then "" else "(" ++ intercalate ", " ["Lyn_.Wire " ++ v | v <- d.vars] ++ ") => "
                    in "{-# LINE " ++ show d.pos.line ++ " " ++ show s.rel ++ " #-}\n"
                       ++ (if "Generic" `isInfixOf` d.derives then "" else "deriving stock instance Lyn_.Generic " ++ t ++ "\n{-# LINE " ++ show d.pos.line ++ " " ++ show s.rel ++ " #-}\n")
                       ++ "instance " ++ ctx ++ "Lyn_.Wire " ++ t ++ "\n"
