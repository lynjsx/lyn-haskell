{-# LANGUAGE FieldSelectors, OverloadedStrings #-}
-- | GHC inside of lynh: compiles the generated modules with Lyn's own steps in between, and says what went wrong in the
-- words and at the places of the .lynh files.
module Compiler.Ghc (Job (..), Message (..), Types, withGhc, compile, plainMessages) where

import Compiler.Js
import Compiler.Rename
import Control.Exception (SomeException, displayException)
import Control.Monad
import Data.Char
import Data.Data (Data, cast, gmapQ)
import Data.IORef
import Data.List
import Data.Map.Strict qualified as Map
import Data.Maybe
import GHC
import GHC.Core.Opt.Pipeline.Types
import GHC.Driver.Env
import GHC.Driver.Make (ModIfaceCache, loadWithCache, newIfaceCache)
import GHC.Driver.Monad (modifySession, reflectGhc, reifyGhc)
import GHC.Driver.Plugins
import GHC.Driver.Ppr (showSDocForUser)
import GHC.Driver.Session
import GHC.Plugins (CoreM, ModGuts (..), CoreBind, Bind (..), Expr (..), Alt (..), CoreExpr, liftIO, moduleUnit, stringToUnit, unitString, showSDocOneLine, defaultSDocContext, renderWithContext, SDoc, sdocLineLength, moduleNameString, moduleName)
import GHC.Core.Type (tidyTopType)
import GHC.Tc.Types (TcGblEnv (..))
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.Name (nameOccName)
import GHC.Types.Var (Id, varName, varType)
import GHC.Utils.Outputable (SDocContext (..), Depth (..), mkUserStyle, neverQualify, ppr)
import GHC.Types.Error (MessageClass (..), Severity (..), mkUnknownDiagnostic)
import GHC.Types.SourceError
import GHC.Types.Tickish
import GHC.Unit.Module.Graph (mkModuleGraph)
import GHC.Utils.Logger
import System.Directory
import System.FilePath

data Job = Job
  { libdir, packageDb, outDir, srcDir, jsDir :: FilePath, optimise, link :: Bool, output :: FilePath, linkArgs :: [String], targets :: [FilePath], jobInfo :: Maybe Info, extra :: [String], threads :: Int, typesTo :: Maybe (IORef Types) }

-- | For the editor: the names of each file with their places and types
type Types = Map.Map FilePath [((Int, Int), String, String)]

data Message = Message { msgError :: Bool, msgFile :: FilePath, msgLine, msgCol, msgEndLine, msgEndCol :: Int, msgText :: String } deriving (Show, Eq)

-- | One GHC for many compiles: lynh dev keeps it, with everything it knows
withGhc :: Job -> ((Job -> IO (Bool, [Message])) -> IO a) -> IO a
withGhc job k = do
  infoRef <- newIORef job
  said <- newIORef []
  cache <- newIfaceCache
  runGhc (Just (libdir job)) $ do
    setup job infoRef said
    reifyGhc $ \s -> k $ \j -> do
      writeIORef infoRef j
      writeIORef said []
      ok <- reflectGhc (compile1 cache j) s
      l <- readIORef said
      pure (ok, reverse l)

compile :: Job -> IO (Bool, [Message])
compile job = withGhc job (\run -> run job)

setup :: Job -> IORef Job -> IORef [Message] -> Ghc ()
setup job ref said = do
  d0 <- getSessionDynFlags
  logger <- getLogger
  let opts = [ "-package-db", packageDb job, "-package", "text", "-package", "containers", "-i" ++ srcDir job, "-outputdir", outDir job
             , "-g1", "-w", "-no-hs-main", "-threaded", "-fno-omit-yields", "-fdefer-diagnostics" ]
             ++ (if isJust (jobInfo job) then ["-Werror=missing-fields", "-Werror=missing-methods", "-Werror=incomplete-record-updates"] else [])
             ++ (if optimise job then ["-O1", "-split-sections"] else ["-O0"]) ++ [ "-X" ++ x | isJust (jobInfo job), x <- haskellExtensions ] ++ extra job
  (d1, _, _) <- parseDynamicFlags logger d0 (map noLoc (delete "-split-sections" (delete "-fdefer-diagnostics" opts)))
  setSessionDynFlags d1 { parMakeCount = Just (ParMakeThisMany (threads job)), ghcMode = CompManager }
  pushLogHookM (const (hook said))
  modifySession $ \e -> e { hsc_plugins = (hsc_plugins e) { staticPlugins = [StaticPlugin (PluginWithArgs (plugin ref) [])] } }

haskellExtensions :: [String]
haskellExtensions = ["GHC2021", "OverloadedStrings", "LambdaCase", "OverloadedRecordDot", "DuplicateRecordFields", "NamedFieldPuns", "RecordWildCards", "MultiWayIf", "DerivingStrategies", "DeriveAnyClass", "BlockArguments", "ExtendedDefaultRules", "UndecidableInstances", "FlexibleContexts", "NoMonomorphismRestriction"]

compile1 :: ModIfaceCache -> Job -> Ghc Bool
compile1 cache job = handleSourceError (\e -> printException e >> pure False) $ do
  d <- getSessionDynFlags
  let d' = d { ghcLink = if link job then LinkBinary else NoLink, outputFile_ = if link job then Just (output job) else Nothing
             , ldInputs = [ if "-" `isPrefixOf` a then Option a else FileOption "" a | link job, a <- linkArgs job ] }
  setSessionDynFlags d'
  ts <- mapM (\t -> guessTarget t Nothing Nothing) (targets job)
  setTargets ts
  succeeded <$> loadWithCache (Just cache) mkUnknownDiagnostic LoadAllTargets

hook :: IORef [Message] -> LogAction
hook said _ cls sp doc = case cls of
  MCDiagnostic sev _ _ | sev `elem` [SevError, SevWarning] -> put (sev == SevError)
  MCFatal -> put True
  _ -> pure ()
  where
    put e = do
      let t = renderWithContext defaultSDocContext { sdocLineLength = 100 } doc
          m = case sp of
            RealSrcSpan r _ -> Message e (unpack (srcSpanFile r)) (srcSpanStartLine r) (srcSpanStartCol r) (srcSpanEndLine r) (srcSpanEndCol r) t
            _ -> Message e "" 1 1 1 1 t
      atomicModifyIORef' said (\l -> (m : l, ()))
    unpack = filter (/= '"') . show

plugin :: IORef Job -> Plugin
plugin ref = defaultPlugin
  { pluginRecompile = purePlugin
  , renamedResultAction = \_ env g -> do
      job <- liftIO (readIORef ref)
      g' <- maybe pure (\i -> rename i (stringToUnit "lyn")) (jobInfo job) g
      pure (env, g')
  , typeCheckResultAction = \_ _ env -> do
      job <- liftIO (readIORef ref)
      forM_ (typesTo job) $ \r -> liftIO $ do
        let l = namesOf (tcg_binds env)
            byFile = Map.map sort (Map.fromListWith (++) [ (f, [x]) | (f, x) <- l ])
        modifyIORef' r (Map.union byFile)
      pure env
  , installCoreToDos = \_ todo -> pure (CoreDoPluginPass "Lyn" (toJs ref) : todo) }

-- | Every name in the checked code, where it stands and its type
namesOf :: Data a => a -> [(FilePath, ((Int, Int), String, String))]
namesOf x = [ y | Just n <- [cast x], y <- one n ] ++ concat (gmapQ namesOf x)
  where
    one :: LIdP GhcTc -> [(FilePath, ((Int, Int), String, String))]
    one n = case getLocA n of
      RealSrcSpan r _ | t <- occNameString (nameOccName (varName (unLoc n))) -> [ (filter (/= '"') (show (srcSpanFile r)), ((srcSpanStartLine r, srcSpanStartCol r), t, typed (unLoc n))) | '$' `notElem` t ]
      _ -> []
    typed v = unwords (words (renderWithContext defaultSDocContext { sdocStyle = mkUserStyle neverQualify AllTheWay } (ppr (tidyTopType (varType (v :: Id))))))

toJs :: IORef Job -> ModGuts -> CoreM ModGuts
toJs ref g = do
  job <- liftIO (readIORef ref)
  let m = moduleNameString (moduleName (mg_module g))
  unless (m == "Main") $ liftIO $ do
    let (ds, ps) = moduleJs (stringToUnit "lyn") g
        f = jsDir job </> m ++ ".js-parts"
    createDirectoryIfMissing True (jsDir job)
    writeFile (f ++ ".new") (unlines (map show ds ++ ["--"] ++ map show ps))
    renameFile (f ++ ".new") f
  pure g { mg_binds = map unbind (mg_binds g) }
  where
    unbind = \case { NonRec b e -> NonRec b (untick e); Rec l -> Rec [ (b, untick e) | (b, e) <- l ] }
    untick :: CoreExpr -> CoreExpr
    untick e = case e of
      Tick SourceNote {} x -> untick x
      Tick t x -> Tick t (untick x)
      App f a -> App (untick f) (untick a)
      Lam b x -> Lam b (untick x)
      Let b x -> Let (unbind b) (untick x)
      Case s b t as -> Case (untick s) b t [ Alt c bs (untick x) | Alt c bs x <- as ]
      Cast x c -> Cast (untick x) c
      _ -> e

-- ------------------------------------------------------------------------------------------------ in words for people

-- | What GHC says, without what only the generated Haskell has
plainMessages :: [Message] -> [Message]
plainMessages = nubBy (\a b -> msgFile a == msgFile b && msgLine a == msgLine b && msgCol a == msgCol b) . map tidy . dropFollowing
  where
    -- a value whose type isn't known makes many mistakes: the first says it
    dropFollowing l
      | any usesIt l = [ m | m <- l, not (follows m), not (unknown m) || usesIt m ]
      | otherwise = l
      where unknown m = "Ambiguous type variable" `isInfixOf` msgText m
            usesIt m = unknown m && maybe False (\u -> takeWhile (/= '’') u `notElem` internal) (after "arising from a use of ‘" (replaceAll "Lyn_." "" (msgText m)))
            follows m = maybe False (isVar . snd) (fieldOf (msgText m))
    isVar t = case t of { c : r -> isLower c && all isAlphaNum r; _ -> False }
    -- HasField "name" Type Result
    fieldOf t = do
      r <- after "HasField" t
      let (f, r2) = break (== '"') (drop 1 (dropWhile isSpace r))
          (ty, _) = oneType (dropWhile isSpace (drop 1 r2))
      if null f then Nothing else Just (f, ty)
    oneType = \case
      '(' : r -> close (1 :: Int) r
      s -> break isSpace s
    close n = \case
      ')' : r | n == 1 -> ("", r)
              | otherwise -> put ')' (close (n - 1) r)
      '(' : r -> put '(' (close (n + 1) r)
      c : r -> put c (close n r)
      [] -> ("", "")
    put c (a, b) = (c : a, b)
    internal = ["block", "bound", "hole", "attr", "on", "onAt", "cap", "capIf", "capRows", "stateAt", "contextAt", "liveAt", "liveFromAt", "callAs", "wire", "param", "arg", "fn", "comp", "withKey", "keyed", "readState"]
    tidy m = m { msgText = clean (msgText m) }
    clean t
      | Just r <- after "LYN:" t = r
      | otherwise = explain (dropBullet (unwrapped (intercalate "\n" (map (own . replaceAll "Lyn_." "") (keep (lines t))))))
    dropBullet s = fromMaybe s (stripPrefix "• " (dropWhile isSpace s))
    -- names that only the compiler writes, and the State around a value that reads as the value itself
    unwrapped s = foldl' (\x n -> replaceAll ("\n    arising from a use of ‘" ++ n ++ "’") "" (replaceAll (" arising from a use of ‘" ++ n ++ "’") "" x)) s internal
    own l | any (`isPrefixOf` dropWhile isSpace l) ["Expected:", "Actual:"] = replaceAll ": State " ": " l
          | otherwise = l
    explain s
      | Just (f, ty) <- fieldOf s = if isVar ty then "GHC can't tell what has the field " ++ f ++ " here: give the value a type, for example items <- Db.query ... :: Server [Item]" else ty ++ " has no field " ++ f ++ (case splitAt (fromMaybe 0 (elemIndex '.' (reverse ty))) (reverse ty) of { (n@(_ : _), _ : m) -> ", or its fields aren't imported: import " ++ reverse m ++ " (" ++ reverse n ++ " (..))"; _ -> "" })
      | "Ambiguous type variable" `isPrefixOf` s, Just u <- after "arising from a use of ‘" s, name <- takeWhile (/= '’') u =
          "GHC can't tell which type " ++ name ++ " gives here: write it, for example " ++ (if "Db." `isPrefixOf` name then "item <- " ++ name ++ " ... :: Server " ++ (case name of { "Db.one" -> "(Maybe Item)"; "Db.value" -> "Int"; _ -> "[Item]" }) else "(" ++ name ++ " ... :: Int)")
      | Just ty <- wanted "ToHtml" s = "Markup can't show " ++ ty ++ " as it is: show one of its fields, or tshow of it"
      | Just ty <- wanted "ToAttr" s = "An attribute can't hold " ++ ty ++ ": give it a text, a number or a Bool"
      | Just ty <- wanted "Wire" s = ty ++ " can't go between the server and the browser: that can numbers, texts, lists, Maybe, Map, tuples and data types made of these"
      | otherwise = s
    wanted c s = do { r <- stripPrefix ("No instance for ‘" ++ c ++ " ") s; let { t = takeWhile (/= '’') r }; if any (`elem` ["a0", "a", "b"]) (words t) then Nothing else Just (fromMaybe t (stripPrefix "(" t >>= \x -> if ")" `isSuffixOf` x then Just (init x) else Nothing)) }
    -- the lines about where in the expression, and the bindings around it, only repeat what stands in the file
    keep ls = let useful = takeWhile (not . noise) ls in if null useful then take 1 ls else useful
    noise l = let s = dropWhile (\c -> isSpace c || c == '•') l in any (`isPrefixOf` s) ["In the ", "In a ", "In an ", "Relevant bindings include", "Probable fix", "There are instances for"]
    after p s = listToMaybe [ drop (length p) x | x <- tails s, p `isPrefixOf` x ]
    replaceAll a b s = case s of
      [] -> []
      _ | a `isPrefixOf` s -> b ++ replaceAll a b (drop (length a) s)
      c : r -> c : replaceAll a b r
