{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Compiler.Build
import Compiler.Ghc
import Compiler.Project
import Compiler.Rename (noInfo)
import Compiler.Runtime
import System.Directory
import System.Environment
import System.Exit
import System.IO

main :: IO ()
main = getArgs >>= \case
  ["runtime"] -> do { h <- findHome; es <- makeRuntime h.dir h.ghcLib 2; mapM_ (hPutStrLn stderr) es; if null es then pure () else exitFailure }
  ["build", d] -> do
    h <- findHome
    readConfig d >>= \case
      Left e -> print e
      Right c -> do
        app <- analyse c <$> readApp c
        let job = jobOf h Dev c 2
        r <- withGhc job { jobInfo = Just noInfo } (build h Dev app job)
        mapM_ print r.errors
        case r.program of { Just p -> renameFile p (reverse (drop 4 (reverse p))) >> renameFile (reverse (drop 4 (reverse p)) ++ ".json.new") (reverse (drop 4 (reverse p)) ++ ".json"); Nothing -> exitFailure }
  _ -> pure ()
