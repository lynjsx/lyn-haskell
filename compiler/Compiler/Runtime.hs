{-# LANGUAGE OverloadedStrings #-}
-- | Makes runtime/dist/haskell.js: rt/head.js and what the compiler makes of rt/LynRt and lib/Lyn. And puts the code of a
-- component together with everything it uses.
module Compiler.Runtime (makeRuntime, readParts, runtimeNames) where

import Compiler.Ghc
import Compiler.Js
import Control.Monad
import Data.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import System.Directory
import System.FilePath

readParts :: FilePath -> String -> IO ([Def], [Part])
readParts dir m = do
  t <- T.unpack <$> T.readFile (dir </> m ++ ".js-parts")
  let (a, b) = break (== "--") (lines t)
  pure (map read a, map read (drop 1 b))

makeRuntime :: FilePath -> FilePath -> Int -> IO [String]
makeRuntime home0 ghcLib n = withCurrentDirectory home0 $ do
  let home = "" -- so that no folder of this computer gets into the file
      out = home </> "build/rt"
      libMods = ["Lyn.Html", "Lyn.Server", "Lyn.Wire", "Lyn.Json", "Lyn", "Lyn.Auth"]
      rtMods = ["LynRt.Types", "LynRt.Base", "LynRt.Text", "LynRt.Map", "LynRt.Set"]
      job = Job { libdir = ghcLib, packageDb = home </> "build/db", outDir = out, srcDir = home </> "rt", jsDir = out </> "js", optimise = False, link = False, output = "", typesTo = Nothing, linkArgs = []
                , targets = rtMods ++ libMods, jobInfo = Nothing, threads = n
                , extra = ["-i" ++ (home </> "lib"), "-this-unit-id", "lyn", "-fno-code-is-not-wanted" ] ++ ["-X" ++ x | x <- ["GHC2021", "OverloadedStrings", "LambdaCase", "OverloadedRecordDot", "DerivingStrategies", "DefaultSignatures", "DeriveAnyClass"]] }
  createDirectoryIfMissing True out
  (ok, ms) <- compile job { extra = filter (/= "-fno-code-is-not-wanted") job.extra }
  if not ok then pure [ m.msgFile ++ ":" ++ show m.msgLine ++ ": " ++ m.msgText | m <- ms, m.msgError ] else do
    defs <- concat <$> mapM (fmap fst . readParts job.jsDir) (rtMods ++ libMods)
    headJs <- T.unpack <$> T.readFile (home </> "rt/head.js")
    let byHand = handNames headJs
        -- the first one counts: the hand-made, then LynRt.Types, then the rest
        wanted = Map.fromListWith (\_ old -> old) [ (d.defKey, d) | d <- defs, d.defKey `Set.notMember` byHand, isRuntime d.defKey ]
        good = settle (byHand <> Set.fromList [ k ++ "64" | k <- int64s wanted ]) wanted
        dead = [ (k, [ r | (r, _) <- d.defRefs, r `Set.notMember` byHand, r `Map.notMember` good ]) | (k, d) <- Map.toList wanted, k `Map.notMember` good ]
        js = headJs ++ unlines [ "  H." ++ k ++ " = " ++ d.defCode ++ ";" | (k, d) <- Map.toList good ]
             ++ unlines [ "  H." ++ k ++ "64 = H.t(()=>H." ++ k ++ ");" | k <- int64s good ] ++ "  g.__lynh = H;\n})(typeof window !== \"undefined\" ? window : globalThis);\n"
    T.writeFile (home </> "runtime/dist/haskell.js") (T.pack js)
    T.writeFile (home </> "build/haskell.names") (T.pack (unlines (Set.toList byHand ++ Map.keys good ++ [ k ++ "64" | k <- int64s good ])))
    T.writeFile (home </> "build/haskell.missing") (T.pack (unlines [ k ++ ": " ++ unwords (nub r) | (k, r) <- dead ]))
    pure []

-- | Int64 is Int in the browser
int64s :: Map String Def -> [String]
int64s m = [ k | c <- ["Num", "Integral", "Show", "Real", "Enum", "Bounded"], let k = "B$$f" ++ c ++ "Int", k `Map.member` m ]

-- | What stays when everything goes that needs something that isn't there
settle :: Set String -> Map String Def -> Map String Def
settle byHand m = let m' = Map.filter (\d -> all (\(r, _) -> r `Set.member` byHand || r `Map.member` m) d.defRefs) m in if Map.size m' == Map.size m then m else settle byHand m'

handNames :: String -> Set String
handNames t = Set.fromList (concatMap line (lines t))
  where
    line l = concat [ [w] | r <- tails l, Just w <- [word r] ] ++ [ "B$$fSingI" ++ k | "SourceUnpackednessNo" `isInfixOf` l, k <- quoted l ]
    word r = let (w, rest) = span (\c -> c `elem` ("_$" :: String) || c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9') r in
      if isRuntime w && (": " `isPrefixOf` rest || " = " `isPrefixOf` rest) then Just w else Nothing
    quoted s = case break (== '"') s of { (_, _ : r) -> let (a, b) = break (== '"') r in a : quoted (drop 1 b); _ -> [] }

runtimeNames :: FilePath -> IO (Set String)
runtimeNames home = Set.fromList . lines . T.unpack <$> T.readFile (home </> "build/haskell.names")
