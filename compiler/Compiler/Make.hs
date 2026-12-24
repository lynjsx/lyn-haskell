{-# LANGUAGE OverloadedStrings #-}
-- | New projects and new files: lynh new, lynh make:*
module Compiler.Make (new, make) where

import Compiler.Build
import Control.Monad
import Data.ByteString qualified as BS
import Data.Char
import Data.List
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import Data.Time
import Numeric (showHex)
import System.Directory
import System.FilePath
import System.IO

templates :: [String]
templates = ["default", "minimal", "api", "saas"]

new :: [String] -> IO (Either String String)
new r0 = case go Nothing "default" "lynh" r0 of
  Left e -> pure (Left e)
  Right (Nothing, _, _) -> pure (Left usage)
  Right (Just d, t, x)
    | t `notElem` templates -> pure (Left ("There is no template " ++ t ++ ". There are: " ++ intercalate ", " templates))
    | x `notElem` ["lynh", "lhas"] -> pure (Left ("--ext is lynh or lhas, not " ++ x))
    | otherwise -> do
        there <- doesPathExist d
        full <- if there then (\f -> if f then not . null <$> listDirectory d else pure True) =<< doesDirectoryExist d else pure False
        if full then pure (Left (d ++ " is there already, and isn't empty")) else do
          h <- findHome
          copy x (takeFileName (dropTrailingPathSeparator d)) (h.dir </> "runtime/new" </> t) d
          createDirectoryIfMissing True (d </> "database/migrations")
          key <- withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` 32)
          let env = d </> ".env"
          T.writeFile env (T.pack ("APP_ENV=development\nAPP_KEY=" ++ concatMap (\b -> let x = showHex b "" in replicate (2 - length x) '0' ++ x) (BS.unpack key) ++ "\n"))
          setPermissions env (setOwnerReadable True (setOwnerWritable True emptyPermissions))
          pure (Right ("Made a new project in " ++ d ++ ". Start it: lynh dev " ++ d ++ "\n"))
  where
    usage = "Usage: lynh new DIR [--template=" ++ intercalate "|" templates ++ "] [--ext=lynh|lhas]"
    go d t x = \case
      "--ext" : v : r -> go d t v r
      "--template" : v : r -> go d v x r
      a : r | Just v <- stripPrefix "--ext=" a -> go d t v r
            | Just v <- stripPrefix "--template=" a -> go d v x r
            | "-" `isPrefixOf` a -> Left ("new doesn't know " ++ a ++ ". " ++ usage)
            | Nothing <- d -> go (Just a) t x r
      [] -> Right (d, t, x)
      _ -> Left usage

copy :: String -> String -> FilePath -> FilePath -> IO ()
copy ext name from to = do
  createDirectoryIfMissing True to
  ns <- listDirectory from
  forM_ (filter (/= ".DS_Store") ns) $ \n -> do
    dir <- doesDirectoryExist (from </> n)
    let n' | n == "gitignore" = ".gitignore"
           | takeExtension n == ".lynh" = dropExtension n <.> ext
           | otherwise = n
    if dir then copy ext name (from </> n) (to </> n') else do
      t <- T.readFile (from </> n)
      T.writeFile (to </> n') (if n == "lyn.json" then T.replace "\"lynh\"" (T.pack (show ext)) (T.replace "PROJECT" (T.pack (filter (`notElem` ("\"\\" :: String)) name)) t) else if ext /= "lynh" then T.replace ".lynh" (T.pack ('.' : ext)) t else t)

make :: String -> [String] -> IO (Either String String)
make what as = case as of
  [n] | bad n -> pure (Left (n ++ " can't be a name: letters, digits, - and / only"))
      | otherwise -> do
          ext <- extension
          case what of
            "page" -> write ("ui/pages" </> n <.> ext) (page n)
            "component" -> write ("ui/components" </> cap (camel n) <.> ext) (component (camel n))
            "api" -> write ("api" </> n <.> ext) (api n)
            "job" -> write ("jobs" </> camel n <.> ext) (job (camel n))
            "migration" -> do
              t <- formatTime defaultTimeLocale "%Y%m%d%H%M%S" <$> getCurrentTime
              write ("database/migrations" </> (t ++ "_" ++ map (\c -> if c == '-' then '_' else c) n) <.> "sql") ("CREATE TABLE " ++ table n ++ " (\n    id INTEGER PRIMARY KEY,\n    name TEXT NOT NULL,\n    created_at TEXT NOT NULL DEFAULT (datetime('now'))\n);\n\n-- down\nDROP TABLE " ++ table n ++ ";\n")
            _ -> pure (Left ("There is no make:" ++ what ++ ". There are: make:page, make:component, make:api, make:job, make:migration"))
  _ -> pure (Left ("Usage: lynh make:" ++ what ++ " NAME, in the project's folder"))
  where
    bad n = null n || any (\c -> not (isAscii c && (isAlphaNum c || c `elem` ("-_/" :: String)))) n || not (isAlpha (head n)) || "//" `isInfixOf` n
    extension = do
      ok <- doesFileExist "lyn.json"
      t <- if ok then T.readFile "lyn.json" else pure ""
      pure (if "\"lhas\"" `T.isInfixOf` t then "lhas" else "lynh")
    write f t = doesFileExist f >>= \case
      True -> pure (Left (f ++ " is there already"))
      False -> createDirectoryIfMissing True (takeDirectory f) >> T.writeFile f (T.pack t) >> pure (Right ("Made " ++ f ++ "\n"))
    camel n = case split n of { w : ws -> low w ++ concatMap cap ws; [] -> "" }
    split n = case break (`elem` ("-_/" :: String)) n of { (a, _ : r) -> a : split r; (a, []) -> [a] }
    cap = \case { c : r -> toUpper c : r; [] -> [] }
    low = \case { c : r -> toLower c : r; [] -> [] }
    table n = let t = map (\c -> if c == '-' || c == '/' then '_' else c) n in maybe t id (stripPrefix "create_" t)
    page n = unlines [ "-- @Page \"/" ++ n ++ "\"", camel n ++ "Page :: Component", camel n ++ "Page = do", "  count <- state 0", "  return", "    <main>", "      <h1>" ++ cap (camel n) ++ "</h1>", "      <button onClick={count =: count + 1}>Clicked {count} times</button>", "    </main>" ]
    component n = unlines [ n ++ " :: Text -> Component", n ++ " label = do", "  return <div class=\"" ++ n ++ "\">{label}</div>" ]
    api n = unlines [ "data Answer = Answer { name :: Text, size :: Int }", "", "-- @Route \"GET\" \"/api/" ++ n ++ "\"", "-- @Public", camel n ++ " :: Server Answer", camel n ++ " = pure (Answer { name = \"" ++ n ++ "\", size = 1 })" ]
    job n = unlines [ "-- @Job \"" ++ n ++ "\"", n ++ " :: Text -> Server ()", n ++ " name = Env.logValue (\"" ++ n ++ ": \" <> name)" ]
