{-# LANGUAGE OverloadedStrings #-}
-- | What Studio draws of a project: which component shows which, and who reads and changes what they share.
module Compiler.Graph (graphJson, astJson, ownerOf, permissionCalls) where

import Compiler.Front (Kind (..), Pos (..), TagUse (..), Tok (..))
import Compiler.Project
import Data.Char (isUpper)
import Data.List
import Data.Maybe
import Data.Text qualified as T
import Lyn.Json

str :: String -> Json
str = JText . T.pack
num :: Int -> Json
num = JInt . toInteger

-- | The function that a place is in
ownerOf :: Module -> Pos -> Maybe Fun
ownerOf m at = listToMaybe (reverse (sortOn (.pos) [ f | f <- m.funs, f.pos <= at ]))

data Shared = Shared { var, key :: String, first :: Maybe String, writes :: Bool, owner :: String }

-- | cart <- context "cart" 0, and whether the same function changes cart
sharedIn :: Module -> [Shared]
sharedIn m =
  [ Shared v.text (unquote k.text) (if null d then Nothing else Just d) (changed f v.text) (qualified m f)
  | v : a : c : k : r <- tails code, a.text == "<-", c.text == "context", k.kind == KText, v.kind == KName
  , Just f <- [ownerOf m v.pos], isComponent f, let d = unwords (map (.text) (takeWhile (\t -> t.pos.line == k.pos.line) r)) ]
  where
    code = filter (\t -> t.kind `notElem` [KComment, KPragma]) m.toks
    changed f n = or [ True | a : b : _ <- tails code, a.text == n, b.text `elem` ["=:", "+=", "-=", "%=", "<~"], fmap (.name) (ownerOf m a.pos) == Just f.name ]

unquote :: String -> String
unquote = takeWhile (/= '"') . drop 1

-- | Auth.isAllowed "tasks.edit" and Auth.requirePermission "tasks.edit"
permissionCalls :: [Tok] -> [(String, String, Pos)]
permissionCalls ts = [ (f.text, unquote k.text, f.pos) | f : k : _ <- tails (filter ((/= KComment) . (.kind)) ts), f.text `elem` ["Auth.isAllowed", "Auth.requirePermission"], k.kind == KText ]

graphJson :: App -> Json
graphJson app = JObject
  [ ("components", JList [ component m f | (m, f) <- comps ])
  , ("contexts", JList [ JObject [("id", str ("client:" ++ k)), ("key", str k), ("kind", str "client"), ("default", maybe JNull str (listToMaybe (mapMaybe (.first) l))), ("readers", JList (map str (nub (map (.owner) l)))), ("writers", JList (map str (nub [ s.owner | s <- l, s.writes ])))]
                       | l@(s0 : _) <- groupBy (\a b -> a.key == b.key) (sortOn (.key) shared), let k = s0.key ])
  , ("problems", JList [ JObject [("file", str e.file), ("line", num e.line), ("message", str e.message)] | e <- app.errors ]) ]
  where
    comps = [ (m, f) | m <- app.modules, f <- m.funs, isComponent f ]
    shared = concatMap sharedIn app.modules
    is (Just (m, f)) m' f' = m.name == m'.name && f.name == f'.name
    is Nothing _ _ = False
    component m f =
      let route = listToMaybe [ p | (p, m', f') <- app.routes, is (Just (m, f)) m' f' ]
          me = qualified m f
          kind = if is app.layout m f then "layout" else if isJust route || is app.notFound m f then "page" else "component"
      in JObject
        [ ("id", str me), ("name", str f.name), ("file", str m.rel), ("line", num f.pos.line), ("kind", str kind), ("route", maybe JNull str route)
        , ("layouts", JList [ str (qualified lm lf) | kind == "page", not (hasAnn "NoLayout" f), Just (lm, lf) <- [app.layout] ])
        , ("props", JList [ JObject [("name", str n), ("type", str t), ("required", JBool (not ("Maybe " `isPrefixOf` t))), ("default", JNull)] | (n, t) <- props f ])
        , ("renders", JList [ JObject [("component", maybe JNull str (target m t.tagName)), ("tag", str t.tagName), ("props", JList [ str k | (k, _, _) <- t.given ]), ("line", num t.tagPos.line)] | t <- m.places, fmap (.name) (ownerOf m t.tagPos) == Just f.name ])
        , ("contexts", JList [ JObject [("id", str ("client:" ++ s.key)), ("key", str s.key), ("kind", str "client"), ("access", str (if s.writes then "write" else "read")), ("variable", str s.var)] | s <- shared, s.owner == me ]) ]
    -- one record is what the tag gives by its fields
    props f = case f.paramTypes of
      [ty] | Just d <- find (\d -> d.name == ty && not (null d.fields)) (concatMap (.datas) app.modules) -> d.fields
      _ -> [ (if null n then "value" else n, t) | (n, t) <- zip (f.params ++ repeat "") f.paramTypes ]
    target m tag = let l = [ (m', qualified m' f') | (m', f') <- comps, upper f'.name == tag ]
                   in listToMaybe ([ q | (m', q) <- l, m'.name == m.name ] ++ map snd l)
    upper = \case { c : r | not (isUpper c) -> T.unpack (T.toUpper (T.singleton c)) ++ r; s -> s }

-- | One file for Studio: its components, or what is wrong with it
astJson :: Config -> App -> [Err] -> Json
astJson _ app es = JObject
  [ ("ast", JObject [("components", JList [ JObject [("name", str (qualified m f)), ("short", str (upper f.name))] | m <- app.modules, f <- m.funs, isComponent f ])])
  , ("errors", JList [ JObject [("line", num e.line), ("col", num e.col), ("message", str e.message)] | e <- es ]) ]
  where upper = \case { c : r -> T.unpack (T.toUpper (T.singleton c)) ++ r; [] -> [] }
