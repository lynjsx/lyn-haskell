{-# LANGUAGE FieldSelectors, OverloadedStrings #-}
-- | JavaScript out of GHC's Core: what the browser runs of a component, and the functions that this needs. A value is a
-- JavaScript value or a thunk (runtime/dist/haskell.js); Int and Integer are numbers, or BigInt where a number isn't exact.
module Compiler.Js (Def (..), Part (..), Place, moduleJs, mangle, jsString, isRuntime) where

import Control.Monad
import Control.Monad.State.Strict
import Data.ByteString qualified as BS
import Data.Char
import Data.List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Ratio
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error qualified as T
import GHC.Core.Class
import GHC.Core.FVs
import GHC.Plugins hiding ((<>), empty)
import GHC.Types.Literal
import GHC.Types.Name.Occurrence (fieldOcc_maybe)
import GHC.Types.Tickish
import GHC.Types.Unique (getKey)
import Numeric (showHex)

type Place = (Int, Int)

-- | One function or value at the left edge: its code, and what the code uses, each with the place of its first use
data Def = Def { defKey :: String, defCode :: String, defRefs :: [(String, Place)], defPlace :: Place } deriving (Show, Read)

-- | What a component does in the browser. The kind is "block", "bound" or "on"
data Part = Part { partOf, partKind, partName :: String, partNumber :: Int, partCode :: String, partRefs :: [(String, Place)] } deriving (Show, Read)

data S = S { counter :: !Int, place :: !Place, refs :: Map String Place }
type M = State S

data Env = Env { names :: Map Word64' String, loop :: Maybe (Word64', Int, String) }
type Word64' = Integer

uq :: Var -> Word64'
uq = fromIntegral . getKey . getUnique

moduleJs :: Unit -> ModGuts -> ([Def], [Part])
moduleJs lynUnit g = (defs, parts)
  where
    m = mg_module g
    binds = concatMap (\case { NonRec b e -> [(b, e)]; Rec l -> l }) (mg_binds g)
    keys = Map.fromList (go Map.empty (map fst binds))
      where go _ [] = []
            go seen (b : r) = let o = occNameString (getOccName b)
                                  k1 = topKey lynUnit m (nameIn lynUnit m b)
                                  own = isRuntime k1 && any (`isPrefixOf` o) ["$c", "$d", "$s", "$W"] && not ("$dm" `isPrefixOf` o)
                                  k0 = if own then take 2 k1 ++ mangle (filter (/= '.') (moduleNameString (moduleName m))) ++ drop 1 k1 else k1
                                  n = Map.findWithDefault (0 :: Int) k0 seen
                                  k = if n == 0 then k0 else k0 ++ "$" ++ show n
                              in (uq b, k) : go (Map.insert k0 (n + 1) seen) r
    env0 = Env Map.empty Nothing
    ctx = Ctx lynUnit (Map.keysSet keys `seq` keys)
    defs = [ let (c, s) = runState (top ctx env0 b e) (S 0 (0, 0) Map.empty)
             in Def (keys Map.! uq b) c (Map.toList (refs s)) (spanOf b)
           | (b, e) <- binds, not (any (`isPrefixOf` occNameString (getOccName b)) ["$tc", "$krep", "$trModule"]) ]
    parts = concat [ evalState (collect ctx env0 [] "" e) (S 0 (spanOf b) Map.empty) | (b, e) <- binds, unitOf == mainish ]
    unitOf = moduleUnit m
    mainish = unitOf
    spanOf b = case nameSrcSpan (getName b) of { RealSrcSpan r _ -> (srcSpanStartLine r, srcSpanStartCol r); _ -> (0, 0) }

data Ctx = Ctx { cLyn :: Unit, cKeys :: Map Word64' String }

-- ------------------------------------------------------------------------------------------------ names

-- | Is it in runtime/dist/haskell.js, and not in the app?
isRuntime :: String -> Bool
isRuntime k = take 2 k `elem` ["B$", "T$", "M$", "S$", "L$", "J$"]

-- | Two records of a module may have a field of the same name: the constructor's name tells them apart
nameIn :: Unit -> Module -> Var -> String
nameIn lynUnit m v = case fieldOcc_maybe (getOccName v) of
  Just con | moduleUnit m /= lynUnit, unitString (moduleUnit m) == "main" -> unpackFS con ++ "$" ++ o
  _ -> o
  where o = occNameString (getOccName v)

topKey :: Unit -> Module -> String -> String
topKey lynUnit m o
  | "LynRt." `isPrefixOf` mn, r <- rt o = (if r `elem` [ "$f" ++ c ++ "Text" | c <- ["Eq", "Ord", "Show", "Semigroup", "Monoid", "IsString"] ] then "T$" else family (drop 6 mn)) ++ mangle r
  | moduleUnit m == lynUnit = "L$" ++ mangle o
  | isApp = mangle mn ++ "$" ++ mangle o
  | unit' `hasPre` ["text"] = "T$" ++ mangle o
  | "Data.Map" `isPrefixOf` mn = "M$" ++ mangle o
  | "Data.Set" `isPrefixOf` mn = "S$" ++ mangle o
  | mn `elem` ["GHC.Internal.List", "GHC.Internal.Data.OldList"], o `elem` foldables = "B$list_" ++ mangle o
  | mn == "GHC.Internal.Base", o == "foldr" = "B$list_foldr"
  | unit' `hasPre` ["base", "ghc-internal", "ghc-prim", "ghc-bignum"] = "B$" ++ mangle o
  | otherwise = "X$" ++ mangle mn ++ "$" ++ mangle o
  where
    mn = moduleNameString (moduleName m)
    unit' = unitString (moduleUnit m)
    hasPre u = any (`isPrefixOf` u)
    isApp = unit' == "main"
    family = \case { "Js" -> "J$"; "Text" -> "T$"; "Map" -> "M$"; "Set" -> "S$"; _ -> "B$" }
    rt s | Just r <- stripPrefix "dm'" s = "$dm" ++ fromMaybe r (lookup r operators)
         | "'" `isSuffixOf` s = init s
         | otherwise = s
    operators = [("eq", "=="), ("ne", "/="), ("lt", "<"), ("le", "<="), ("gt", ">"), ("ge", ">="), ("then", ">>"), ("right", "*>"), ("left", "<*"), ("ap", "<*>"), ("replace", "<$"), ("minus", "-"), ("slash", "/")]
    foldables = ["foldr", "foldl", "foldl'", "foldr1", "foldl1", "sum", "product", "maximum", "minimum", "and", "or", "any", "all", "concat", "concatMap", "elem", "notElem", "length", "null"]

mangle :: String -> String
mangle = concatMap $ \case
  c | isAscii c && isAlphaNum c || c == '_' || c == '$' -> [c]
  '.' -> "$"
  '\'' -> "$q"
  c -> "$" ++ showHex (ord c) "_"

keyOf :: Ctx -> Id -> String
keyOf ctx v = case Map.lookup (uq v) ctx.cKeys of
  Just k -> k
  Nothing -> maybe ("?" ++ occNameString (getOccName v)) (\m -> topKey ctx.cLyn m (nameIn ctx.cLyn m v)) (nameModule_maybe (getName v))

refer :: String -> M String
refer k = do
  modify' (\s -> s { refs = Map.insertWith (\_ old -> old) k (place s) (refs s) })
  pure (if isRuntime k then "H." ++ k else k)

local :: Env -> Id -> M (String, Env)
local env b = do
  n <- gets counter
  modify' (\s -> s { counter = n + 1 })
  let o = filter (\c -> isAscii c && isAlphaNum c || c == '_') (occNameString (getOccName b))
      nm = (if null o || isDigit (head o) then "v" else o) ++ "$" ++ show n
  pure (nm, env { names = Map.insert (uq b) nm (names env) })

locals :: Env -> [Id] -> M ([String], Env)
locals env = foldM (\(ns, e) b -> do { (n, e') <- local e b; pure (ns ++ [n], e') }) ([], env)

note :: CoreTickish -> M ()
note = \case
  SourceNote sp _ -> modify' (\s -> s { place = (srcSpanStartLine sp, srcSpanStartCol sp) })
  _ -> pure ()

-- | Places only hold inside of the expression they stand at
inside :: M a -> M a
inside act = do { p <- gets place; r <- act; modify' (\s -> s { place = p }); pure r }

-- ------------------------------------------------------------------------------------------------ expressions

isValArg :: CoreExpr -> Bool
isValArg = \case { Type _ -> False; Coercion _ -> False; Cast e _ -> isValArg' e; Tick _ e -> isValArg' e; Var v -> not (isTyVar v || isCoVar v); _ -> True }
  where isValArg' = Compiler.Js.isValArg

unwrap :: CoreExpr -> CoreExpr
unwrap = \case { Cast e _ -> unwrap e; Tick _ e -> unwrap e; Lam b e | isTyVar b || isCoVar b -> unwrap e; App f a | not (Compiler.Js.isValArg a) -> unwrap f; e -> e }

-- | The head and the values it is applied to, without types and casts
call :: CoreExpr -> (CoreExpr, [CoreExpr])
call = go []
  where go as = \case
          App f a | Compiler.Js.isValArg a -> go (a : as) f
                  | otherwise -> go as f
          Cast e _ -> go as e
          Tick _ e -> go as e
          Lam b e | isTyVar b || isCoVar b -> go as e
          e -> (e, as)

valLams :: CoreExpr -> ([Id], CoreExpr)
valLams = go []
  where go bs = \case
          Lam b e | isTyVar b || isCoVar b -> go bs e
                  | otherwise -> go (b : bs) e
          Cast e _ -> go bs e
          Tick t e | null bs, (x : _, _) <- valLams e -> let _ = (t, x) in go bs e
          e -> (reverse bs, e)

top :: Ctx -> Env -> Id -> CoreExpr -> M String
top ctx env b e = case valLams e of
  ([], _) -> do { c <- expr ctx env e; pure ("H.t(()=>" ++ paren c ++ ")") }
  _ -> function ctx env (Just b) e

paren :: String -> String
paren s = if "{" `isPrefixOf` s then "(" ++ s ++ ")" else s

-- | A lambda; with its own name, so that a call of itself at the end is a loop
function :: Ctx -> Env -> Maybe Id -> CoreExpr -> M String
function ctx env self e = inside $ do
  let (bs, body) = valLams e
      selfUq = uq <$> self
      loops = case self of { Just s -> tailCalls s (length bs) body; Nothing -> False }
  if loops then do
    n <- gets counter
    modify' (\s -> s { counter = n + 1 })
    let ps = [ "p" ++ show n ++ "_" ++ show i | i <- [1 .. length bs] ]
    (ns, env') <- locals env bs
    c <- stmt ctx env' { loop = Just (fromJust selfUq, length bs, "p" ++ show n ++ "_") } body
    pure ("(" ++ intercalate "," ps ++ ")=>{for(;;){const " ++ intercalate "," (zipWith (\a p -> a ++ "=" ++ p) ns ps) ++ ";" ++ c ++ "}}")
  else do
    (ns, env') <- locals env bs
    c <- stmt ctx env' { loop = Nothing } body
    pure ("(" ++ intercalate "," ns ++ ")=>" ++ short c)
  where short c | Just r <- stripPrefix "return " c, Just x <- stripSuffix' ";" r, not (';' `elem` x) = paren x
                | otherwise = "{" ++ c ++ "}"
        stripSuffix' a s = reverse <$> stripPrefix (reverse a) (reverse s)

tailCalls :: Id -> Int -> CoreExpr -> Bool
tailCalls f n = go
  where go e = case e of
          Cast x _ -> go x
          Tick _ x -> go x
          Let _ x -> go x
          Case _ _ _ as -> any (\(Alt _ _ x) -> go x) as
          _ | (Var v, as) <- call e -> v == f && length as == n || (occNameString (getOccName v) == "$" && length as >= 2 && go (App (as !! 0) (as !! 1)))
          _ -> False

stmt :: Ctx -> Env -> CoreExpr -> M String
stmt ctx env e = case e of
  Cast x _ -> stmt ctx env x
  Tick t x -> note t >> stmt ctx env x
  Lam b x | isTyVar b || isCoVar b -> stmt ctx env x
  Let bs x -> do
    (c, env') <- letBinds ctx env bs
    (c ++) <$> stmt ctx env' x
  Case s b _ as -> caseOf ctx env s b as
  _ | (Var v, args) <- call e, Just (f, n, pre) <- loop env, uq v == f, length args == n -> do
        cs <- mapM (arg ctx env) args
        k <- gets counter
        modify' (\s -> s { counter = k + 1 })
        let ts = [ "q" ++ show k ++ "_" ++ show i | i <- [1 .. n] ]
        pure ("const " ++ intercalate "," (zipWith (\t c -> t ++ "=" ++ c) ts cs) ++ ";" ++ concat [ pre ++ show i ++ "=" ++ t ++ ";" | (i, t) <- zip [1 :: Int ..] ts ] ++ "continue;")
    | otherwise -> do { c <- expr ctx env e; pure ("return " ++ c ++ ";") }

letBinds :: Ctx -> Env -> CoreBind -> M (String, Env)
letBinds ctx env = \case
  NonRec b _ | isTyVar b || isCoVar b -> pure ("", env)
  NonRec b x -> do
    c <- if isUnliftedType (idType b) then force <$> inside (expr ctx env { loop = Nothing } x) else arg ctx env x
    (n, env') <- local env b
    pure ("const " ++ n ++ "=" ++ c ++ ";", env')
  Rec l -> do
    (ns, env') <- locals env (map fst l)
    cs <- forM l $ \(b, x) -> case valLams x of
      ([], _) -> do { c <- inside (expr ctx env' { loop = Nothing } x); pure ("H.t(()=>" ++ paren c ++ ")") }
      _ -> function ctx env' (Just b) x
    pure (concat [ "const " ++ n ++ "=" ++ c ++ ";" | (n, c) <- zip ns cs ], env')

force :: String -> String
force c = "H.e(" ++ c ++ ")"

-- | A value that is worked out when somebody needs it
arg :: Ctx -> Env -> CoreExpr -> M String
arg ctx env0 e0 = inside $ case e0 of
  _ | isCallStack e0 -> pure "null"
  _ -> go (skip e0)
  where
    env = env0 { loop = Nothing }
    skip = \case { Cast x _ -> skip x; Lam b x | isTyVar b || isCoVar b -> skip x; App f a | not (Compiler.Js.isValArg a) -> skip f; x -> x }
    go e = case e of
      Tick t x -> note t >> go (skip x)
      Var v | isNothing (isDataConWorkId_maybe v), isNothing (isDataConWrapId_maybe v) -> expr ctx env e
      Lit _ -> expr ctx env e
      Lam _ _ -> function ctx env Nothing e
      _ | cheap e -> expr ctx env e
        | otherwise -> do { c <- expr ctx env e; pure ("H.t(()=>" ++ paren c ++ ")") }
    -- building it costs nothing: a text, or a constructor with values that wait
    cheap e = case call e of
      (Var v, as) | Just d <- isDataConWorkId_maybe v `orElse` isDataConWrapId_maybe v -> length as <= dataConRepArity d && not (any isBanged (dataConImplBangs d) && not (null as)) && all lazyOk as && (not (unboxes d) || all literal as)
                  | n <- occNameString (getOccName v), n `elem` ["unpackCString#", "unpackCStringUtf8#"] -> True
                  | occNameString (getOccName v) == "fromString", [_, s] <- as, (Var u, [Lit _]) <- call s -> "unpackCString" `isPrefixOf` occNameString (getOccName u)
      _ -> False
    lazyOk _ = True
    literal x = case skip x of { Lit _ -> True; Tick _ y -> literal y; _ -> False }
    orElse a b = if isJust a then a else b

isCallStack :: CoreExpr -> Bool
isCallStack e = case e of
  Var v -> look (idType v)
  Cast x _ -> isCallStack x || look' e
  Tick _ x -> isCallStack x
  _ -> look' e
  where look t = case tyConAppTyCon_maybe t of { Just tc -> occNameString (getOccName tc) `elem` ["IP", "CallStack"]; _ -> False }
        look' x = case x of { Lit _ -> False; Lam _ _ -> False; Type _ -> False; Coercion _ -> False; _ -> look (exprType x) }

unboxes :: DataCon -> Bool
unboxes d = occNameString (getOccName d) `elem` ["I#", "W#", "C#", "D#", "F#", "I64#", "I32#", "I16#", "I8#", "W8#", "W16#", "W32#", "W64#", "IS"] && isBaseCon d

isBaseCon :: DataCon -> Bool
isBaseCon d = maybe False ((/= "main") . unitString . moduleUnit) (nameModule_maybe (getName d))

expr :: Ctx -> Env -> CoreExpr -> M String
expr ctx env0 e0 = case e0 of
  Tick t x -> inside (note t >> expr ctx env x)
  Cast x _ -> expr ctx env x
  Type _ -> pure "0"
  Coercion _ -> pure "0"
  Lit l -> pure (literalJs l)
  Var _ -> apply e0
  App {} -> apply e0
  Lam b x | isTyVar b || isCoVar b -> expr ctx env x
          | otherwise -> function ctx env Nothing e0
  Case s b _ as | Just (yes, no) <- boolAlts as, unusedB b [yes, no] -> do
    c <- cond ctx env s
    y <- expr ctx env yes
    n <- expr ctx env no
    pure ("(" ++ c ++ "?" ++ y ++ ":" ++ n ++ ")")
  _ -> do { c <- stmt ctx env e0; pure ("(()=>{" ++ c ++ "})()") }
  where
    env = env0 { loop = Nothing }
    isBool e = maybe True (== boolTyCon) (tyConAppTyCon_maybe (exprType e))
    unusedB b es = not (any (\x -> b `elemVarSet` exprFreeVars x) es)
    apply e = do
      let (f, as) = call e
      case f of
        Var v -> variable e v as
        Lit l | null as -> pure (literalJs l)
        _ -> do { h <- expr ctx env f; args <- mapM (arg ctx env) as; pure (applyJs h args) }
    variable e v as
      | Just n <- Map.lookup (uq v) (names env) = if null as then pure n else applyJs n <$> mapM (arg ctx env) as
      | Just d <- isDataConWorkId_maybe v = con d False as
      | Just d <- isDataConWrapId_maybe v = con d True as
      | Just cls <- isClassOpId_maybe v, d : rest <- as = method cls v d rest
      | Just cls <- isClassOpId_maybe v = pure (if isNewTyCon (classTyCon cls) then "(d=>d)" else "(d=>H.e(d)." ++ mangle (occNameString (getOccName v)) ++ ")")
      | isJust (Map.lookup (uq v) ctx.cKeys) = global v as
      | otherwise = special e v (occNameString (getOccName v)) as
    global v as = do { k <- refer (keyOf ctx v); applyJs k <$> mapM (arg ctx env) as }
    method cls v d rest
      | o == "dataToTag#", [x] <- rest = (\c -> "H.tag(" ++ c ++ ")") . force <$> expr ctx env x
      | o == "fromString", [s] <- rest, isText d, Just t <- stringLit s = pure (jsString t)
      | o == "fromInteger", [x] <- rest, Just n <- integerLit x, Just how <- numeric d = pure (how n)
      | o == "fromRational", [x] <- rest, dictName d == "$fFractionalDouble", Just r <- ratioLit x = pure (doubleJs r)
      | isNewTyCon (classTyCon cls) = do { h <- expr ctx env d; applyJs h <$> mapM (arg ctx env) rest }
      | otherwise = do
          h <- expr ctx env d
          applyJs (force h ++ "." ++ mangle o) <$> mapM (arg ctx env) rest
      where o = occNameString (getOccName v)
    dictName d = case call d of { (Var x, []) -> occNameString (getOccName x); _ -> "" }
    isText d = dictName d == "$fIsStringText"
    numeric d = case dictName d of
      "$fNumInt" -> Just (\n -> intJs (wrap64 n))
      "$fNumInteger" -> Just intJs
      "$fNumDouble" -> Just (\n -> doubleJs (fromInteger n))
      _ -> Nothing
    special e v o as = case (o, as) of
      ("$", f : x : r) -> apply (mkApps' f (x : r))
      ("unpackCString#", [s]) | Lit (LitString b) <- unwrap s -> pure ("H.s(" ++ jsString (decode8 b) ++ ")")
      ("unpackCStringUtf8#", [s]) | Lit (LitString b) <- unwrap s -> pure ("H.s(" ++ jsString (decode8 b) ++ ")")
      (_, [s]) | "unpackCString" `isPrefixOf` o -> (\c -> "H.s(" ++ force c ++ ")") <$> expr ctx env s
      ("unpackFoldrCString#", s : r) -> do { k <- refer "B$list_foldr"; c <- expr ctx env s; applyJs ("((f,z)=>H.a(" ++ k ++ ",[f,z,H.s(" ++ force c ++ ")]))") <$> mapM (arg ctx env) r }
      ("unpackAppendCString#", [s, x]) | Lit (LitString b) <- unwrap s -> do { k <- refer "B$$2b_$2b_"; y <- arg ctx env x; pure ("H.a2(" ++ k ++ ",H.s(" ++ jsString (decode8 b) ++ ")," ++ y ++ ")") }
      ("seq", a : b : r) | isBase v -> do { x <- expr ctx env a; y <- expr ctx env (mkApps' b r); pure ("(" ++ force x ++ "," ++ y ++ ")") }
      (_, _ : _) | o `elem` ["noinline", "lazy", "inline", "oneShot", "coerce", "unsafeCoerce#", "runRW#", "considerAccessible"], isBase v -> let a : r = as in expr ctx env (mkApps' a r)
      ("tagToEnum#", [x]) | isBool e -> (\c -> "(" ++ c ++ "===1)") <$> expr ctx env x
                          | otherwise -> (\c -> "H.n(" ++ c ++ ")") <$> expr ctx env x
      ("dataToTagSmall#", [x]) -> (\c -> "H.tag(" ++ force c ++ ")") <$> expr ctx env x
      ("dataToTagLarge#", [x]) -> (\c -> "H.tag(" ++ force c ++ ")") <$> expr ctx env x
      (_, [a, b]) | Just op <- lookup o primops, isPrim v -> (\x y -> "(" ++ x ++ op ++ y ++ "?1:0)") <$> expr ctx env a <*> expr ctx env b
                  | Just op <- lookup o arith, isPrim v -> (\x y -> "H." ++ op ++ "(" ++ x ++ "," ++ y ++ ")") <$> expr ctx env a <*> expr ctx env b
      ("callAs", d1 : d2 : _ : r) | keyOf ctx v == "L$callAs" -> do
        k <- refer "L$callAs"
        c1 <- pure "0" <* pure d1
        c2 <- arg ctx env d2
        rs <- mapM (arg ctx env) r
        pure (applyJs k (c1 : c2 : "0" : rs))
      _ -> global v as
    isPrim v = maybe False ((== "GHC.Prim") . moduleNameString . moduleName) (nameModule_maybe (getName v)) || isBase v
    isBase v = maybe False (\m -> any (`isPrefixOf` unitString (moduleUnit m)) ["ghc-prim", "ghc-internal", "base"]) (nameModule_maybe (getName v))
    mkApps' = foldl App
    con d wrapper as
      | unboxes d = case as of
          a : _ -> expr ctx env a
          [] -> pure "(x=>x)"
      | o == "IP" || o == "IN", isBaseCon d, [a] <- as, Lit (LitNumber _ n) <- unwrap a = pure (intJs (if o == "IN" then negate n else n))
      | isNewTyCon (dataConTyCon d) = case as of
          [] -> pure "(x=>x)"
          a : r -> expr ctx env (mkApps' a r)
      | Just cls <- tyConClass_maybe (dataConTyCon d) = dictionary cls as
      | dataConTyCon d == boolTyCon = pure (if o == "True" then "true" else "false")
      | length as < n = do
          have <- mapM (field') (zip [0 ..] as)
          let more = [ "y" ++ show i | i <- [length as .. n - 1] ]
              made = build (have ++ [ if i `elem` strictOnes then force y else y | (i, y) <- zip [length as ..] more ])
          pure ("((" ++ intercalate "," more ++ ")=>" ++ made ++ ")")
      | otherwise = build <$> mapM field' (zip [0 ..] as)
      where
        o = occNameString (getOccName d)
        n = dataConRepArity d - length [ () | not wrapper, False ]
        tag = dataConTag d - 1
        dicts = length (dataConTheta d)
        strictOnes = [ i + dicts | wrapper, (i, b) <- zip [0 ..] (dataConSrcBangs' d), b ]
        field' (i, a) = if i `elem` strictOnes then force <$> expr ctx env a else arg ctx env a
        build fs = if null fs then "H.n(" ++ show tag ++ ")" else "H.c(" ++ show tag ++ ",[" ++ intercalate "," fs ++ "])"
    dictionary cls as = do
      let sels = [ mangle (occNameString (getOccName s)) | s <- classAllSelIds cls ]
      cs <- mapM (arg ctx env) as
      pure ("({" ++ intercalate "," (zipWith (\s c -> s ++ ":" ++ c) sels cs) ++ "})")

dataConSrcBangs' :: DataCon -> [Bool]
dataConSrcBangs' d = map isBanged (dataConImplBangs d)

applyJs :: String -> [String] -> String
applyJs f = \case
  [] -> f
  [a] -> "H.a1(" ++ f ++ "," ++ a ++ ")"
  [a, b] -> "H.a2(" ++ f ++ "," ++ a ++ "," ++ b ++ ")"
  as -> "H.a(" ++ f ++ ",[" ++ intercalate "," as ++ "])"

primops, arith :: [(String, String)]
primops = [("==#", "==="), ("/=#", "!=="), ("<#", "<"), (">#", ">"), ("<=#", "<="), (">=#", ">="), ("eqChar#", "==="), ("neChar#", "!=="), ("ltChar#", "<"), ("gtChar#", ">"), ("leChar#", "<="), ("geChar#", ">=")
          , ("==##", "==="), ("/=##", "!=="), ("<##", "<"), (">##", ">"), ("<=##", "<="), (">=##", ">="), ("eqWord#", "==="), ("ltWord#", "<")]
arith = [("+#", "J$addInt"), ("-#", "J$subInt"), ("*#", "J$mulInt")]

wrap64 :: Integer -> Integer
wrap64 n = let r = n `mod` (2 ^ (64 :: Int)) in if r >= 2 ^ (63 :: Int) then r - 2 ^ (64 :: Int) else r

intJs :: Integer -> String
intJs n | abs n > 9007199254740991 = if n < 0 then "(" ++ show n ++ "n)" else show n ++ "n"
        | n < 0 = "(" ++ show n ++ ")"
        | otherwise = show n

doubleJs :: Rational -> String
doubleJs r | denominator r == 1, abs (numerator r) < 10 ^ (15 :: Int) = if r < 0 then "(" ++ show (numerator r) ++ ")" else show (numerator r)
           | otherwise = let d = fromRational r :: Double in if isInfinite d then (if d > 0 then "Infinity" else "(-Infinity)") else if d < 0 then "(" ++ show d ++ ")" else show d

literalJs :: Literal -> String
literalJs = \case
  LitChar c -> show (ord c)
  LitNumber _ n -> intJs n
  LitString b -> jsString (decode8 b)
  LitDouble r -> doubleJs r
  LitFloat r -> doubleJs r
  _ -> "null"

decode8 :: BS.ByteString -> String
decode8 b = nulls (T.unpack (T.decodeUtf8With T.lenientDecode b))
  where nulls s = s

stringLit :: CoreExpr -> Maybe String
stringLit e = case call e of
  (Var v, [s]) | "unpackCString" `isPrefixOf` occNameString (getOccName v), Lit (LitString b) <- unwrap s -> Just (decode8 b)
  (Var v, []) | occNameString (getOccName v) == "[]" -> Just ""
  _ -> Nothing

integerLit :: CoreExpr -> Maybe Integer
integerLit e = case call e of
  (Var v, [s]) | Lit (LitNumber _ n) <- unwrap s -> case occNameString (getOccName v) of { "IS" -> Just n; "IP" -> Just n; "IN" -> Just (negate n); _ -> Nothing }
  _ -> Nothing

ratioLit :: CoreExpr -> Maybe Rational
ratioLit e = case call e of
  (Var v, [a, b]) | occNameString (getOccName v) == ":%", Just x <- integerLit a, Just y <- integerLit b, y /= 0 -> Just (x % y)
  _ -> Nothing

-- | A text of JavaScript that can stand in a <script> too
jsString :: String -> String
jsString s = "\"" ++ concatMap one s ++ "\""
  where one c = case c of
          '"' -> "\\\""
          '\\' -> "\\\\"
          '\n' -> "\\n"
          '<' -> "\\u003c"
          _ | c < ' ' || c == '\x7f' || c == '\x2028' || c == '\x2029' -> hex4 (ord c)
            | c >= '\xD800' && c < '\xE000' -> "\\ufffd"
            | c > '\xFFFF' -> let n = ord c - 0x10000 in hex4 (0xD800 + n `div` 1024) ++ hex4 (0xDC00 + n `mod` 1024)
            | otherwise -> [c]
        hex4 n = let h = showHex n "" in "\\u" ++ replicate (4 - length h) '0' ++ h

-- ------------------------------------------------------------------------------------------------ case

boolAlts :: [CoreAlt] -> Maybe (CoreExpr, CoreExpr)
boolAlts as = case as of
  [Alt a _ x, Alt b _ y] | Just t <- known a, maybe (b == DEFAULT) (== not t) (known b) -> Just (if t then (x, y) else (y, x))
                         | a == DEFAULT, Just t <- known b -> Just (if t then (y, x) else (x, y))
  _ -> Nothing
  where known = \case { DataAlt d | dataConTyCon d == boolTyCon -> Just (occNameString (getOccName d) == "True"); _ -> Nothing }

cond :: Ctx -> Env -> CoreExpr -> M String
cond ctx env s = case s of
  Tick t x -> note t >> cond ctx env x
  _ | (Var v, [x]) <- call s, occNameString (getOccName v) == "tagToEnum#", Just t <- tyConAppTyCon_maybe (exprType s), t == boolTyCon, Case {} <- s -> expr ctx env x
    | otherwise -> force <$> inside (expr ctx env s)

caseOf :: Ctx -> Env -> CoreExpr -> Id -> [CoreAlt] -> M String
caseOf ctx env s b as
  | null as = do { c <- expr ctx env s; pure ("return " ++ force c ++ ";") }
  | Just (yes, no) <- boolAlts as = do
      c <- cond ctx env s
      if used b [yes, no] then do
        (n, env') <- local env b
        y <- stmt ctx env' yes
        z <- stmt ctx env' no
        pure ("const " ++ n ++ "=" ++ c ++ ";if(" ++ n ++ "){" ++ y ++ "}" ++ z)
      else do { y <- stmt ctx env yes; z <- stmt ctx env no; pure ("if(" ++ c ++ "){" ++ y ++ "}" ++ z) }
  | otherwise = do
      c <- (case s of { Tick t x -> inside (note t >> expr ctx env x); _ -> inside (expr ctx env s) })
      (n, env') <- local env b
      let (defaults, others) = partition (\(Alt a _ _) -> a == DEFAULT) as
          ordered = others ++ defaults
      parts <- forM (zip [1 :: Int ..] ordered) $ \(i, Alt a bs x) -> do
        let vs = filter (\v -> not (isTyVar v || isCoVar v)) bs
        (ns, env2) <- locals env' vs
        let final = i == length ordered
            fields = case a of
              DataAlt d | unboxes d -> concat [ "const " ++ v ++ "=" ++ n ++ ";" | v <- take 1 ns ]
                        | otherwise -> concat [ "const " ++ v ++ "=" ++ n ++ ".a[" ++ show k ++ "];" | (k, v, w) <- zip3 [0 :: Int ..] ns vs, used w [x] ]
              _ -> ""
            test = case a of
              DataAlt d | dataConTyCon d == boolTyCon -> n ++ "===" ++ (if occNameString (getOccName d) == "True" then "true" else "false")
                        | otherwise -> n ++ ".t===" ++ show (dataConTag d - 1)
              LitAlt l -> n ++ "===" ++ literalJs l
              DEFAULT -> "true"
        body <- inside (stmt ctx env2 x)
        pure (if final then fields ++ body else "if(" ++ test ++ "){" ++ fields ++ body ++ "}")
      pure ("const " ++ n ++ "=" ++ force c ++ ";" ++ concat parts)
  where used v es = any (\x -> v `elemVarSet` exprFreeVars x) es

-- ------------------------------------------------------------------------------------------------ components

-- | block, bound and onAt in a component, each with the lets around it that it needs
collect :: Ctx -> Env -> [CoreBind] -> String -> CoreExpr -> M [Part]
collect ctx env around comp = go around comp
  where
    go bs c e = case e of
      Tick t x -> note t >> go bs c x
      Cast x _ -> go bs c x
      Lam _ x -> go bs c x
      Let b x -> (++) <$> (concat <$> mapM (go bs c) (rhssOfBind b)) <*> go (b : bs) c x
      Case s _ _ as -> (++) <$> go bs c s <*> (concat <$> mapM (\(Alt _ _ x) -> go bs c x) as)
      App {} | (Var v, as) <- call e, k <- keyOf ctx v, isNothing (Map.lookup (uq v) (names env)) -> case (k, as) of
                 ("L$component", [n, _, _, x]) -> go bs (fromMaybe c (stringLit n)) x
                 ("L$block", [d, n, x]) -> (: []) <$> part bs c "block" (num n) "" d x
                 ("L$bound", [d, n, a, x]) -> (: []) <$> part bs c "bound" (num n) (fromMaybe "?" (lit a)) d x
                 ("L$onAt", [d, n, a, x]) -> (: []) <$> part bs c "on" (num n) (fromMaybe "?" (lit a)) d x
                 ("L$contextAt", [_, n, a, _]) -> pure [Part c "context" (fromMaybe "?" (stringLit n) ++ "\t" ++ fromMaybe "?" (lit a)) 0 "" []]
                 (w, _ : _) | w `elem` ["L$liveAt", "L$liveFromAt"] -> pure [Part c "live" "" 0 "" []]
                 _ -> concat <$> mapM (go bs c) as
             | (f, as) <- call e -> concat <$> mapM (go bs c) (f : as)
      _ -> pure []
    lit a = case call a of
      (Var v, [_, s]) | occNameString (getOccName v) == "fromString" -> stringLit s
      _ -> stringLit a
    num n = case call n of
      (Var _, [x]) | Lit (LitNumber _ i) <- unwrap x -> fromInteger i
      _ -> case unwrap n of { Lit (LitNumber _ i) -> fromInteger i; _ -> 0 }
    part bs c kind n nm d x = do
      p0 <- get
      let whole = needed bs (d : travels x)
          (code, s) = runState (closureJs whole kind d x) p0 { refs = Map.empty }
      put s { refs = refs p0 }
      pure (Part c kind nm n code (Map.toList (refs s)))
    -- what goes to the browser: not the values, which the server works out and which may be secrets that stay there
    travels x = case call x of
      (Var v, as) -> case (keyOf ctx v, as) of
        ("L$capState", [d, _, _, r]) -> d : travels r
        ("L$cap", [d, _, _, r]) -> d : travels r
        ("L$capIf", [d, _, _, _, r]) -> d : travels r
        ("L$capRows", [d, _, _, _, _, r]) -> d : travels r
        ("L$dyn", [f]) -> [f]
        _ -> [x]
      _ -> [x]
    needed bs es = pick bs (unionVarSets (map exprFreeVars es))
      where pick [] _ = []
            pick (b : r) fv | any (`elemVarSet` fv) (bindersOf b) = b : pick r (unionVarSets (fv : map exprFreeVars (rhssOfBind b)))
                            | otherwise = pick r fv
    closureJs lets kind d x = do
      (pre, env') <- foldM (\(p, e) b -> do { (c, e') <- letBinds ctx e b; pure (p ++ c, e') }) ("", env) (reverse lets)
      v <- peel env' [] x
      dj <- arg ctx env' d
      conv <- case kind of
        "block" -> do { t <- toOf env' "L$toHtml" dj; pure ("H.html(H.a1(" ++ t ++ "," ++ v ++ "),$s)") }
        "bound" -> do { t <- toOf env' "L$toAttr" dj; pure ("H.attr(H.a1(" ++ t ++ "," ++ v ++ "))") }
        _ -> do { t <- toOf env' "L$toHandler" dj; pure ("H.event(H.a2(" ++ t ++ "," ++ v ++ ",$e))") }
      pure (pre ++ "return " ++ conv ++ ";")
    -- ToAttr and ToHandler have one method, so their dictionary is the method
    toOf _ which dj = pure (if which == "L$toHtml" then "H.e(" ++ dj ++ ").toHtml" else dj)
    peel env' acc x = case call x of
      (Var v, as) -> case (keyOf ctx v, as) of
        ("L$capState", [d, n, _, r]) -> do { dj <- arg ctx env' d; peel env' (("H.state($s," ++ jsString (fromMaybe "?" (stringLit n)) ++ "," ++ dj ++ ")") : acc) r }
        ("L$cap", [d, n, _, r]) -> do { dj <- arg ctx env' d; peel env' (("H.prop($p," ++ show ("k" ++ show (num n :: Int)) ++ "," ++ dj ++ ")") : acc) r }
        ("L$capRows", [d, _, _, n, _, r]) -> do { dj <- arg ctx env' d; peel env' (("H.prop($p," ++ show ("k" ++ show (num n :: Int)) ++ "," ++ dj ++ ")") : acc) r }
        ("L$capIf", [d, _, n, _, r]) -> do { dj <- arg ctx env' d; peel env' (("H.prop($p," ++ show ("k" ++ show (num n :: Int)) ++ "," ++ dj ++ ")") : acc) r }
        ("L$dyn", [f]) -> do { fj <- expr ctx env' f; pure (applyJs fj acc) }
        _ -> applyJs <$> expr ctx env' x <*> pure acc
      _ -> applyJs <$> expr ctx env' x <*> pure acc
