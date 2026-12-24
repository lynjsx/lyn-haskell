{-# LANGUAGE MultiWayIf, FieldSelectors, TypeFamilies, OverloadedStrings #-}
-- | What Lyn changes in a file after GHC has found every name and before it checks the types: what follows state becomes
-- a function that the browser runs too, with exactly the values it needs. Every expression keeps its place in the file.
module Compiler.Rename (Info (..), noInfo, rename) where

import Control.Monad
import Data.Data hiding (Fixity)
import Data.Functor (($>))
import Data.IORef
import Data.List (find, nub, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word
import GHC.Builtin.Names (bindMName, returnMName)
import GHC.Data.Bag (bagToList, mapBagM)
import GHC.Hs
import GHC.Iface.Env (lookupOrig)
import GHC.Plugins hiding (empty, (<>))
import GHC.Tc.Errors.Types (mkTcRnUnknownMessage)
import GHC.Tc.Utils.Monad (TcM, addErrAt)
import GHC.Tc.Utils.Monad qualified as Tc
import GHC.Types.Basic (Origin (..))
import GHC.Types.Error (mkPlainError, noHints)
import GHC.Types.SourceText
import GHC.Types.Unique (getKey)
import Language.Haskell.Syntax.Basic (FieldLabelString (..))

data Info = Info
  { comps :: Map (String, String) Bool       -- ^ components, and whether only some may see them
  , rpcs :: Map (String, String) Int         -- ^ what the browser may call, and how many values it takes
  , handlers :: Map (String, String) Int     -- ^ functions that end with Handler, and how many values they take
  }

noInfo :: Info
noInfo = Info Map.empty Map.empty Map.empty

type E = LHsExpr GhcRn

data LetB = LetB { group :: (RecFlag, LHsBinds GhcRn), sigs :: [LSig GhcRn], binders :: [Name], copied, moving, acting :: Bool }

data Env = Env
  { info :: Info, here :: String, counter :: IORef Int, keyNumbers :: IORef (Map (Word64, Maybe String) Int), lyn :: String -> TcM Name
  , states :: NameSet          -- what state gave
  , lets :: [LetB]             -- the last one first
  , values :: NameSet          -- known when the page is drawn: parameters, and what came out of the database
  }

rename :: Info -> Unit -> HsGroup GhcRn -> TcM (HsGroup GhcRn)
rename inf unit g = case hs_valds g of
  XValBindsLR (NValBinds groups ss) -> do
    m <- moduleNameString . moduleName . Tc.tcg_mod <$> Tc.getGblEnv
    let orig o = lookupOrig (mkModule unit (mkModuleName "Lyn.Server")) (mkVarOcc o)
        env (c, k) = Env inf m c k orig emptyNameSet [] emptyNameSet
    groups' <- forM groups $ \(r, bs) -> do
      bs' <- mapBagM (top env m) bs
      pure (r, bs')
    pure g { hs_valds = XValBindsLR (NValBinds groups' ss) }
  _ -> pure g
  where
    top env m b = case unLoc b of
      f@FunBind { fun_id = L _ n } | nameModule_maybe n /= Nothing -> do
        c <- liftIO ((,) <$> newIORef 1 <*> newIORef Map.empty)
        let e = env c
            o = occ n
        fb <- if Map.member (m, o) inf.comps then componentF e (m ++ "." ++ o) (Map.findWithDefault False (m, o) inf.comps) f
          else if Map.member (m, o) inf.handlers then browser e f
          else serverE e f
        pure (b $> fb)
      _ -> do { c <- liftIO ((,) <$> newIORef 1 <*> newIORef Map.empty); serverE (env c) b }

occ :: Name -> String
occ = occNameString . nameOccName

bad :: SrcSpan -> String -> String -> TcM ()
bad l code t = addErrAt l (mkTcRnUnknownMessage (mkPlainError noHints (text ("LYN:" ++ code ++ ":" ++ t))))

-- ------------------------------------------------------------------------------------------------ small tools

modOf :: Name -> String
modOf n = maybe "" (moduleNameString . moduleName) (nameModule_maybe n)

is :: String -> Name -> Bool
is o n = occ n == o && modOf n == "Lyn.Server"

isL :: [String] -> E -> Bool
isL os e = case strip e of { L _ (HsVar _ (L _ n)) -> any (`is` n) os || (occ n `elem` os && modOf n `elem` ["Lyn.Internal", "Lyn.Html"]); _ -> False }

isBase :: [String] -> E -> Bool
isBase os e = case strip e of { L _ (HsVar _ (L _ n)) -> occ n `elem` os && take 3 (modOf n) `elem` ["GHC", "Dat"]; _ -> False }

strip :: E -> E
strip = \case
  L _ (HsPar _ e) -> strip e
  L l (XExpr (ExpandedThingRn _ e)) -> strip (L l e)
  e -> e

-- | f a b c, also when a $ stands in it
spine :: E -> (E, [E])
spine e0 = go (strip e0) []
  where go e as = case e of
          L _ (HsApp _ f a) -> go (strip f) (a : as)
          L _ (HsAppType _ f _) -> go (strip f) as
          L _ (OpApp _ f o a) | isBase ["$"] o, (g, bs) <- spine f -> (g, bs ++ [a] ++ as)
          _ -> (e, as)

-- | Every expression in it, from the outside in, until the function takes one over
walk :: forall m a. (Monad m, Data a) => (HsExpr GhcRn -> Maybe (m (HsExpr GhcRn))) -> a -> m a
walk f = go
  where
    go :: forall b. Data b => b -> m b
    go x | Just Refl <- eqT @b @(HsExpr GhcRn) = case f x of
             Just r -> r
             Nothing | XExpr (ExpandedThingRn o e) <- x -> XExpr . ExpandedThingRn o <$> go e
                     | otherwise -> gmapM go x
         | Just Refl <- eqT @b @NameSet = pure x
         | Just Refl <- eqT @b @SrcSpanAnnA = pure x
         | otherwise = gmapM go x

-- | The names that are used in it
used :: Data a => a -> [Name]
used = nub . go
  where
    go :: forall b. Data b => b -> [Name]
    go x | Just Refl <- eqT @b @(HsExpr GhcRn) = case x of
             HsVar _ (L _ n) -> [n]
             XExpr (ExpandedThingRn _ e) -> go e
             _ -> concat (gmapQ go x)
         | Just Refl <- eqT @b @NameSet = []
         | Just Refl <- eqT @b @SrcSpanAnnA = []
         | otherwise = concat (gmapQ go x)

app :: E -> [E] -> E
app = foldl (\f a -> L (getLoc f) (HsApp noExtField f (par a)))

par :: E -> E
par e@(L l x) = case x of { HsVar {} -> e; HsLit {} -> e; HsPar {} -> e; _ -> L l (HsPar noExtField e) }

var :: SrcSpanAnnA -> Name -> E
var l n = L l (HsVar noExtField (noLocA n))

fnE :: Env -> SrcSpanAnnA -> String -> TcM E
fnE env l o = var l <$> env.lyn o

str :: SrcSpanAnnA -> String -> E
str l s = L l (HsLit noExtField (HsString NoSourceText (mkFastString s)))

intE :: SrcSpanAnnA -> Int -> E
intE l n = L l (HsLit noExtField (HsInt noExtField (mkIntegralLit n)))

bool :: SrcSpanAnnA -> Bool -> E
bool l b = var l (getName (if b then trueDataCon else falseDataCon))

list :: SrcSpanAnnA -> [E] -> E
list l es = L l (ExplicitList noExtField es)

lam :: SrcSpanAnnA -> [Name] -> E -> E
lam l ns e = foldr (\n b -> L l (HsPar noExtField (L l (HsLam noAnn LamSingle (mkMatchGroup (Generated OtherExpansion DoPmc) (noLocA [mkSimpleMatch (LamAlt LamSingle) [noLocA (VarPat noExtField (noLocA n))] b])))))) e ns

fresh :: String -> TcM Name
fresh s = Tc.newNameAt (mkVarOcc s) noSrcSpan

namesOf :: LHsBinds GhcRn -> [Name]
namesOf = collectHsBindsBinders CollNoDictBinders

addLets :: HsLocalBinds GhcRn -> Env -> Env
addLets bs env = case bs of
  HsValBinds _ (XValBindsLR (NValBinds groups ss)) -> foldl one env groups
    where one e (r, b) = let ns = namesOf b
                             us = used b
                             mov = any (movingName e) us || any (is "on") us
                             act = actsIn e us
                             html = any (\n -> is "el" n || is "embed" n || is "txt" n) us
                         in e { lets = LetB (r, b) [s | s <- ss, about ns s] ns (mov || html || isFun b || act) mov act : lets e }
  _ -> env
  where
    isFun b = or [ any (\(L _ m) -> not (null (m_pats m))) (unLoc (mg_alts (fun_matches f))) | L _ f@FunBind {} <- bagToList b ]
    about ns s = case unLoc s of
      TypeSig _ xs _ -> any ((`elem` ns) . unLoc) xs
      InlineSig _ x _ -> unLoc x `elem` ns
      _ -> False

-- | Is it something to do in the browser? A let may hold that: let add by = n =: n + by
actsIn :: Env -> [Name] -> Bool
actsIn env = any (\n -> any (`is` n) assigns || browserAction n || maybe False acting (letOf env n))

-- | navigate and the like, not what only looks at the event
browserAction :: Name -> Bool
browserAction n = modOf n == "Lyn.Browser" && occ n `notElem` ["targetValue", "targetChecked", "targetScroll", "targetFiles", "eventKey", "dragData", "formValue"]

-- | What a let or where holds, on the server
letsE :: Env -> HsLocalBinds GhcRn -> TcM (HsLocalBinds GhcRn)
letsE env0 = \case
  bs@(HsValBinds x (XValBindsLR (NValBinds groups ss))) -> do
    let env = addLets bs env0
    groups' <- forM groups $ \(r, b) -> (,) r <$> if actsIn env (used b) then browser env b else serverE env b
    HsValBinds x . XValBindsLR . (`NValBinds` ss) <$> pure groups'
  bs -> serverE env0 bs

addValues :: [Name] -> Env -> Env
addValues ns env = env { values = extendNameSetList env.values ns }

letOf :: Env -> Name -> Maybe LetB
letOf env n = find ((n `elem`) . binders) env.lets

-- | Does it change in the browser?
movingName :: Env -> Name -> Bool
movingName env n = n `elemNameSet` env.states || maybe False moving (letOf env n)

moves :: Data a => Env -> a -> Bool
moves env e = let us = used e in any (movingName env) us || any (is "on") us

-- | Does state decide which way it goes, also in a guard?
movesCase :: Env -> E -> MatchGroup GhcRn E -> Bool
movesCase env s mg = moves env s || any (\(L _ m) -> any (\(L _ (GRHS _ g _)) -> moves (addLets (grhssLocalBinds (m_grhss m)) env) g) (grhssGRHSs (m_grhss m))) (unLoc (mg_alts mg))

-- ------------------------------------------------------------------------------------------------ a component

componentF :: Env -> String -> Bool -> HsBind GhcRn -> TcM (HsBind GhcRn)
componentF env name guarded f = do
  ms <- forM (unLoc (mg_alts (fun_matches f))) $ \(L l m) -> do
    let env1 = addValues (collectPatsBinders CollNoDictBinders (m_pats m)) env
        GRHSs x gs wh = m_grhss m
        env2 = addLets wh env1
    wh' <- letsE env1 wh
    gs' <- forM gs $ \(L gl (GRHS gx guards body)) -> do
      guards' <- serverE env2 guards
      let env3 = addValues (collectLStmtsBinders CollNoDictBinders guards) env2
      body' <- tailE env3 body
      wrap <- fnE env (getLoc body) "component"
      let ld = getLoc body
      pure (L gl (GRHS gx guards' (app wrap [str ld name, bool ld guarded, bool ld (hasState body), body'])))
    pure (L l m { m_grhss = GRHSs x gs' wh' })
  pure f { fun_matches = (fun_matches f) { mg_alts = mg_alts (fun_matches f) $> ms } }

hasState :: E -> Bool
hasState e = any (\n -> any (`is` n) ["state", "live", "liveFrom", "context"]) (used e)

-- | The last expression of a component: it gives the markup
tailE :: Env -> E -> TcM E
tailE env e@(L l x) = case x of
  HsPar p a -> L l . HsPar p <$> tailE env a
  XExpr (ExpandedThingRn o a) -> do { L _ a' <- tailE env (L l a); pure (L l (XExpr (ExpandedThingRn o a'))) }
  HsDo t fl@(DoExpr _) (L sl ss) -> L l . HsDo t fl . L sl <$> stmts env ss
  HsApp t f a | isReturn f -> L l . HsApp t f <$> markup env a
  OpApp t f o a | isBase ["$"] o, isReturn f -> L l . OpApp t f o <$> markup env a
  HsLet t bs a -> do { bs' <- letsE env bs; L l . HsLet t bs' <$> tailE (addLets bs env) a }
  HsIf t c a b
    | moves env c -> decided
    | otherwise -> L l <$> (HsIf t <$> serverE env c <*> tailE env a <*> tailE env b)
  HsMultiIf t gs
    | any (\(L _ (GRHS _ g _)) -> moves env g) gs -> decided
    | otherwise -> L l . HsMultiIf t <$> forM gs (grhs tailE env)
  HsCase t s mg
    | movesCase env s mg -> decided
    | otherwise -> do { s' <- serverE env s; L l . HsCase t s' <$> alts tailE env mg }
  _ -> serverE env e
  where
    -- state decides what is shown: both ways go to the browser, and neither may work on the server
    decided = case pureTail e of
      Right m -> do
        r <- var l <$> Tc.newNameAt (mkVarOcc "r") noSrcSpan
        let _ = r
        b <- blockOf env m
        pure (L l (HsApp noExtField (var l (returnName' ())) (par b)))
      Left at -> do
        bad (getLocA at) "STATE" "State decides whether this runs, and that happens in the browser: nothing can be fetched here. Fetch it before the if, or in a function with -- @Rpc"
        pure e
    returnName' () = returnMName

isReturn :: E -> Bool
isReturn = isBase ["return", "pure"]

-- | "do let ...; return x" without its return
pureTail :: E -> Either E E
pureTail e@(L l x) = case x of
  HsPar _ a -> pureTail a
  XExpr (ExpandedThingRn _ a) -> pureTail (L l a)
  HsApp _ f a | isReturn f -> Right a
  OpApp _ f o a | isBase ["$"] o, isReturn f -> Right a
  HsLet t bs a -> L l . HsLet t bs <$> pureTail a
  HsIf t c a b -> L l <$> (HsIf t c <$> pureTail a <*> pureTail b)
  HsMultiIf t gs -> L l . HsMultiIf t <$> traverse (\(L gl (GRHS g ss b)) -> L gl . GRHS g ss <$> pureTail b) gs
  HsCase t s mg -> (\as -> L l (HsCase t s mg { mg_alts = as })) <$> traverse (traverse (traverse alt)) (mg_alts mg)
  HsDo _ (DoExpr _) (L _ ss) -> foldr lets' (Left e) ss
    where lets' (L _ s) r = case s of
            LetStmt _ bs -> L l . HsLet noExtField bs <$> r
            LastStmt _ b _ _ -> pureTail b
            BodyStmt _ b _ _ -> Left b
            BindStmt _ _ b -> Left b
            _ -> Left e
  _ -> Left e
  where alt m = (\gs -> m { m_grhss = (m_grhss m) { grhssGRHSs = gs } }) <$> traverse (\(L gl (GRHS g ss b)) -> L gl . GRHS g ss <$> pureTail b) (grhssGRHSs (m_grhss m))

grhs :: (Env -> E -> TcM E) -> Env -> LGRHS GhcRn E -> TcM (LGRHS GhcRn E)
grhs k env (L gl (GRHS g ss b)) = do
  ss' <- serverE env ss
  L gl . GRHS g ss' <$> k (addValues (collectLStmtsBinders CollNoDictBinders ss) env) b

alts :: (Env -> E -> TcM E) -> Env -> MatchGroup GhcRn E -> TcM (MatchGroup GhcRn E)
alts k env mg = do
  as <- forM (unLoc (mg_alts mg)) $ \(L ml m) -> do
    let env1 = addValues (collectPatsBinders CollNoDictBinders (m_pats m)) env
        GRHSs x gs wh = m_grhss m
        env2 = addLets wh env1
    wh' <- letsE env1 wh
    gs' <- mapM (grhs k env2) gs
    pure (L ml m { m_grhss = GRHSs x gs' wh' })
  pure mg { mg_alts = mg_alts mg $> as }

stmts :: Env -> [ExprLStmt GhcRn] -> TcM [ExprLStmt GhcRn]
stmts _ [] = pure []
stmts env (L l s : rest) = case s of
  BindStmt x p@(L _ (VarPat _ (L _ n))) e
    | Just make <- stateful -> do
        e' <- make
        (L l (BindStmt x p e') :) <$> stmts env { states = extendNameSet env.states n } rest
    where
      le = getLoc e
      (h, as) = spine e
      stateful
        | isL ["state"] h, [a] <- as = Just (build "stateAt" [str le (occ n)] [a])
        | isL ["context"] h, [k, a] <- as = Just $ do
            unless (isText k) $ bad (getLocA k) "STATE" "The name of a context is written as a text here: cart <- context \"cart\" []"
            build "contextAt" [str le (occ n)] [k, a]
        | isL ["live"] h, [k, a] <- as = Just (build "liveAt" [str le (occ n)] [k, a])
        | isL ["liveFrom"] h, [k, a] <- as = Just $ case spine a of
            (L _ (HsVar _ (L _ fnm)), args) | Map.member (modOf fnm, occ fnm) env.info.rpcs -> do
              unless (null args) $ bad (getLocA a) "LIVE" "liveFrom asks the function again without values: give it a function that takes none"
              build "liveFromAt" [str le (occ n), str le (modOf fnm ++ "." ++ occ fnm)] [k, a]
            _ -> do
              bad (getLocA a) "LIVE" "liveFrom needs a function with -- @Rpc, since the browser asks it again"
              pure e
        | otherwise = Nothing
      isText k = case strip k of { L _ (HsOverLit _ OverLit { ol_val = HsIsString {} }) -> True; L _ (HsLit _ HsString {}) -> True; _ -> False }
      build o pre post = do
        f <- fnE env le o
        app f . (pre ++) <$> mapM (serverE env) post
  BindStmt x p e -> do
    e' <- serverE env e
    (L l (BindStmt x p e') :) <$> stmts (addValues (collectPatBinders CollNoDictBinders p) env) rest
  LetStmt x bs -> do
    bs' <- letsE env bs
    (L l (LetStmt x bs') :) <$> stmts (addLets bs env) rest
  LastStmt x e a b -> do
    e' <- tailE env e
    (L l (LastStmt x e' a b) :) <$> stmts env rest
  _ -> (:) <$> serverE env (L l s) <*> stmts env rest

-- ------------------------------------------------------------------------------------------------ on the server

assigns :: [String]
assigns = ["=:", "+=", "-=", "%=", "<~"]

-- | State reads as its first value, and markup is looked through for what changes in the browser
serverE :: Data a => Env -> a -> TcM a
serverE env = walk one
  where
    one = \case
      HsVar _ (L nl n)
        | n `elemNameSet` env.states -> Just (unLoc . (`app` [var noSrcSpanA n]) <$> fnE env noSrcSpanA "readState")
        | any (`is` n) ["state", "context", "live", "liveFrom"] -> Just (HsVar noExtField (L nl n) <$ bad (getLocA (L nl n)) "STATE"
            (occ n ++ " stands on a line of its own in a component: name <- " ++ occ n ++ " ..."))
        | any (`is` n) assigns -> Just (HsVar noExtField (L nl n) <$ bad (getLocA (L nl n)) "STATE"
            "State changes in the browser, when something happens there: in onClick={...}, onInput={...} or onMount={...}")
      e@(HsApp {}) | isMarkupE (noLocA e) -> Just (unLoc <$> markup env (noLocA e))
      e@(HsPar _ (L l a)) | isMarkupE (L l a) -> Just (unLoc <$> markup env (noLocA e))
      _ -> Nothing

-- | Is it surely Html?
isMarkupE :: E -> Bool
isMarkupE e = let (h, as) = spine e in isL ["el", "embed", "many", "withKey"] h && not (null as)

isEmpty' :: E -> Bool
isEmpty' = isBase ["mempty"]

-- | An expression that gives Html
markup :: Env -> E -> TcM E
markup env e@(L l x) = case x of
  HsPar p a -> L l . HsPar p <$> markup env a
  XExpr (ExpandedThingRn o a) -> do { L _ a' <- markup env (L l a); pure (L l (XExpr (ExpandedThingRn o a'))) }
  HsIf t c a b | not (moves env c) -> L l <$> (HsIf t <$> serverE env c <*> markup env a <*> markup env b)
  HsMultiIf t gs | not (any (\(L _ (GRHS _ g _)) -> moves env g) gs) -> L l . HsMultiIf t <$> forM gs (grhs markup env)
  HsCase t s mg | not (movesCase env s mg) -> do { s' <- serverE env s; L l . HsCase t s' <$> alts markup env mg }
  HsLet t bs a -> do { bs' <- letsE env bs; L l . HsLet t bs' <$> markup (addLets bs env) a }
  HsApp {} | (h, as) <- spine e -> case as of
    [n, tag, attrs, kids] | isL ["el"] h -> do
      attrs' <- each (attribute env n) attrs
      kids' <- each (markup env) kids
      pure (L l (HsPar noExtField (app h [n, tag, attrs', kids'])))
    [kids] | isL ["many"] h -> L l . HsPar noExtField . app h . (: []) <$> each (markup env) kids
    [k, a] | isL ["withKey"] h -> do { k' <- serverE env k; a' <- markup env a; pure (L l (HsPar noExtField (app h [k', a']))) }
    [a] | isL ["txt"] h -> pure e
        | isL ["hole"] h -> hole h a
        | isL ["embed"] h, (c, args) <- spine a ->
            if any (movesOutside env) args then blockOf env e
              else do { args' <- mapM slot args; pure (L l (HsPar noExtField (app h [app c args']))) }
    _ -> other
  _ -> other
  where
    other | moves env e = blockOf env e
          | otherwise = serverE env e
    each k es = case strip es of
      L el' (ExplicitList t xs) -> L el' . ExplicitList t <$> mapM k xs
      _ -> serverE env es
    hole h a
      | not (moves env a) = L l . HsPar noExtField . app h . (: []) <$> serverE env a
      | descends a = L l . HsPar noExtField . app h . (: []) <$> markup env a
      | otherwise = blockOf env a
    -- the server decides which of these is shown, so each is looked at by itself
    descends a = case strip a of
      L _ (HsIf _ c p q) -> not (moves env c) && any htmlish [p, q]
      L _ (HsMultiIf _ gs) -> not (any (\(L _ (GRHS _ g _)) -> moves env g) gs) && any (\(L _ (GRHS _ _ b)) -> htmlish b) gs
      L _ (HsCase _ s mg) -> not (movesCase env s mg) && any (\(L _ m) -> any (\(L _ (GRHS _ _ b)) -> htmlish b) (grhssGRHSs (m_grhss m))) (unLoc (mg_alts mg))
      L _ (HsLet _ _ b) -> htmlish b
      a' -> isMarkupE a'
    htmlish a = isMarkupE a || descends a
    -- what stands between a component's tags belongs to this one
    slot a = case strip a of
      a' | isMany a' -> if moves env a' then do { o <- fnE env l "outer"; m <- markup env a'; pure (par (app o [m])) } else serverE env a
      L al (RecordCon r c fs) | any (isMany . strip . hfbRHS . unLoc) (rec_flds fs) -> do
        fs' <- forM (rec_flds fs) $ \(L fl b) -> do { r' <- slot (hfbRHS b); pure (L fl b { hfbRHS = r' }) }
        pure (par (L al (RecordCon r c fs { rec_flds = fs' })))
      _ -> serverE env a

isMany :: E -> Bool
isMany a = case spine a of { (h, [_]) -> isL ["many"] h; _ -> False }

-- | Does something change in what a component gets, besides what stands between its tags?
movesOutside :: Env -> E -> Bool
movesOutside env a = case strip a of
  a' | isMany a' -> False
  L _ (RecordCon _ _ fs) -> or [ movesOutside env (hfbRHS b) | L _ b <- rec_flds fs ]
  a' -> moves env a'

attribute :: Env -> E -> E -> TcM E
attribute env n e = case spine e of
  (h, [name, v])
    | isL ["on"] h -> go "onAt" name v
    | isL ["attr"] h, moves env v -> go "bound" name v
  _ -> serverE env e
  where
    l = getLoc e
    go o name v = do
      f <- fnE env l o
      d <- closure env v
      pure (app f [n, name, d])

blockOf :: Env -> E -> TcM E
blockOf env e = do
  n <- liftIO (atomicModifyIORef' env.counter (\c -> (c + 1, c)))
  f <- fnE env (getLoc e) "block"
  d <- closure env e
  pure (L (getLoc e) (HsPar noExtField (app f [intE (getLoc e) n, d])))

-- ------------------------------------------------------------------------------------------------ what the browser runs

data Cond = Cond Bool E | Pat E (LMatch GhcRn E)
  | Needed [Name]   -- in a let: only when one of its names is needed
  | RowsOf Name     -- not a condition: the value is gone through, and this is what each row is called

-- (the outermost comes last: it is asked first, since if isJust x then fromJust x ... may count on it)
type Key = (Name, Maybe (FastString, E))   -- a value, or one field of it

-- | An expression with everything it needs from around it: state, values, and the lets that it stands on
closure :: Env -> E -> TcM E
closure env e0 = do
  let l = getLoc e0
      needed = go [] (used e0)
        where go seen [] = seen
              go seen (n : q) | n `elem` seen = go seen q
                              | Just b <- letOf env n, copied b = go (n : seen) (used (snd (group b)) ++ q)
                              | otherwise = go (n : seen) q
      copies = reverse [ b | b <- env.lets, copied b, any (`elem` needed) (binders b) ]
      sts = [ n | n <- needed, n `elemNameSet` env.states ]
      isValue n = n `elemNameSet` env.values || maybe False (not . copied) (letOf env n)
      whole = foldr (\b x -> L l (HsLet noExtField (HsValBinds noAnn (XValBindsLR (NValBinds [group b] (sigs b)))) x)) e0 copies
      everywhere = places isValue whole
      occurs = [ (k, cs) | (k@(n, _), cs) <- everywhere, isValue n ]
      uses n = [ cs | ((m, _), cs) <- everywhere, m == n ]
      known = Known (plainLets whole) uses
      wholes = nub [ n | ((n, Nothing), _) <- occurs ]
      keys = [ (n, Nothing) | n <- wholes ] ++ nubKeys [ k | (k@(n, Just _), _) <- occurs, n `notElem` wholes ]
      nubKeys = Map.elems . Map.fromList . map (\k@(n, f) -> ((getKey (nameUnique n), unpackFS . fst <$> f), k))
      sameKey (n, f) (m, g) = n == m && (fmap fst f == fmap fst g || f `isNone` () )
      isNone f () = isNothing f
  fields <- forM [ k | k@(_, Just _) <- keys ] $ \k@(n, Just (f, _)) -> (,) k <$> fresh (occ n ++ "_" ++ unpackFS f)
  let swap = \case
        ex | Just (n, f, _) <- projection isValue ex, Just (_, v) <- find (\((m, g), _) -> m == n && fmap fst g == Just f) fields -> Just (HsVar noExtField (noLocA v))
        _ -> Nothing
      nameOfKey k@(n, _) = maybe n snd (find (\((m, g), _) -> m == n && fmap fst g == fmap fst (snd k)) fields)
      plain = runIdentity' (walk (fmap Run . swap) whole)
  body <- browser env plain
  d <- fnE env l "dyn"
  let start = app d [lam l (map nameOfKey keys ++ sts) body]
      -- of rows that are only gone through, the fields that are used, with what must hold for each
      rowsOf (_, Just _) = Nothing
      rowsOf (n, Nothing) = case [ [ r | RowsOf r <- take 1 cs ] | ((m, Nothing), cs) <- occurs, m == n ] of
        rss | all (not . null) rss, us <- [ u | r <- concat rss, u@((m, _), _) <- places (== r) whole, m == r ], all (isJust . snd . fst) us ->
                Just (Map.toList (Map.fromListWith (++) [ (unpackFS f, [cs]) | ((_, Just (f, _)), cs) <- us ]))
        _ -> Nothing
  numbered <- forM keys $ \k@(n, f) -> do
    i <- liftIO (atomicModifyIORef' env.keyNumbers (\m -> let q = (getKey (nameUnique n), if isJust (rowsOf k) then Just ("rows " ++ show (Map.size m)) else unpackFS . fst <$> f) in case Map.lookup q m of { Just i -> (m, i); Nothing -> (Map.insert q (Map.size m + 1) m, Map.size m + 1) }))
    pure (i, k)
  withCaps <- foldM (\acc (i, k@(n, f)) -> do
      let conds = [ cs | (k', cs) <- occurs, sameKey k k' ]
          holds = mapM (fmap (conj l) . mapM (possible env known l) . reverse)
      may <- holds conds
      value <- serverE env (maybe (var l n) snd f)
      let allowed = nub' may
      if | Just fs <- rowsOf k -> do
             fs' <- forM fs $ \(g, css) -> do { ok <- disj l <$> holds css; pure (if isTrue ok then str l g else L l (HsPar noExtField (L l (HsIf noExtField ok (str l g) (str l ""))))) }
             c <- fnE env l "capRows"
             pure (app c [disj l allowed, list l fs', intE l i, value, acc])
         | any isTrue allowed || null allowed -> do { c <- fnE env l "cap"; pure (app c [intE l i, value, acc]) }
         | otherwise -> do { c <- fnE env l "capIf"; pure (app c [disj l allowed, intE l i, value, acc]) })
    start numbered
  foldM (\acc n -> do { c <- fnE env l "capState"; pure (app c [str l (occ n), var l n, acc]) }) withCaps sts
  where
    nub' = id
    isTrue e = case strip e of { L _ (HsVar _ (L _ n)) -> n == getName trueDataCon; _ -> False }

newtype Run a = Run { runIdentity' :: a }
instance Functor Run where fmap f (Run a) = Run (f a)
instance Applicative Run where { pure = Run; Run f <*> Run a = Run (f a) }
instance Monad Run where Run a >>= k = k a

conj, disj :: SrcSpanAnnA -> [E] -> E
conj l = fold' l "&&" True
disj l = fold' l "||" False

fold' :: SrcSpanAnnA -> String -> Bool -> [E] -> E
fold' l _ unit es0 = case filter (not . isB unit) es0 of
  es | any (isB (not unit)) es -> bool l (not unit)
     | otherwise -> case es of
        [] -> bool l unit
        _ -> foldr1 (\a b -> L l (HsPar noExtField (L l (if unit then HsIf noExtField' a b (bool l False) else HsIf noExtField' a (bool l True) b)))) es
  where isB b e = case strip e of { L _ (HsVar _ (L _ n)) -> n == getName (if b then trueDataCon else falseDataCon); _ -> False }
        noExtField' = noExtField

-- | x.name or name x, when x is a value from the server
projection :: (Name -> Bool) -> HsExpr GhcRn -> Maybe (Name, FastString, E)
projection isValue ex = case ex of
  XExpr (ExpandedThingRn (OrigExpr (HsGetField _ (L _ (HsVar _ (L _ n))) (L _ f))) _) | isValue n -> Just (n, field_label (unLoc (dfoLabel f)), noLocA ex)
  XExpr (ExpandedThingRn (OrigExpr (HsGetField _ (L _ (HsPar _ (L _ (HsVar _ (L _ n))))) (L _ f))) _) | isValue n -> Just (n, field_label (unLoc (dfoLabel f)), noLocA ex)
  HsApp _ s a | L _ (HsRecSel _ (FieldOcc _ (L _ f))) <- strip s, L _ (HsVar _ (L _ n)) <- strip a, isValue n -> Just (n, occNameFS (rdrNameOcc f), noLocA ex)
  HsApp _ s a | L _ (HsVar _ (L _ f)) <- strip s, isFieldOcc (nameOccName f), L _ (HsVar _ (L _ n)) <- strip a, isValue n -> Just (n, occNameFS (nameOccName f), noLocA ex)
  _ -> Nothing

-- | Where the values are used, each with what must hold there
places :: (Name -> Bool) -> E -> [(Key, [Cond])]
places isValue = go []
  where
    go :: forall b. Data b => [Cond] -> b -> [(Key, [Cond])]
    go cs x
      | Just Refl <- eqT @b @(HsExpr GhcRn) = case x of
          _ | Just (n, f, whole) <- projection isValue x -> [((n, Just (f, whole)), cs)]
          HsVar _ (L _ n) -> [((n, Nothing), cs)]
          XExpr (ExpandedThingRn _ e) -> go cs e
          HsIf _ c a b -> go cs c ++ go (Cond True c : cs) a ++ go (Cond False c : cs) b
          OpApp _ a o b | isBase ["&&"] o -> go cs a ++ go (Cond True a : cs) b
                        | isBase ["||"] o -> go cs a ++ go (Cond False a : cs) b
          HsMultiIf _ gs -> guards cs gs
          HsLam _ _ mg | [L _ m] <- unLoc (mg_alts mg), [L _ (GRHS _ [] b)] <- grhssGRHSs (m_grhss m) -> go cs (m_pats m) ++ go cs b
          HsCase _ s mg -> go cs s ++ concat [ go (Pat s m : cs) (grhssLocalBinds (m_grhss (unLoc m))) ++ guards (Pat s m : cs) (grhssGRHSs (m_grhss (unLoc m))) | m <- unLoc (mg_alts mg) ]
          HsApp _ f a | (h, [c]) <- spine f, isBase ["when", "guard"] h -> go cs c ++ go (Cond True c : cs) a
                      | (h, [c]) <- spine f, isBase ["unless"] h -> go cs c ++ go (Cond False c : cs) a
          HsDo _ fl (L _ ss) | listy fl, (rest, L _ (LastStmt _ e _ _) : _) <- break isLast ss ->
            concatMap (rows cs) rest ++ go ([ Cond True g | L _ (BodyStmt _ g _ _) <- rest ] ++ cs) e
          _ -> concat (gmapQ (go cs) x)
      | Just Refl <- eqT @b @(HsLocalBinds GhcRn), HsValBinds _ (XValBindsLR (NValBinds groups _)) <- x =
          concat [ go (if strict b then cs else Needed (namesOf b) : cs) (bagToList b) | (_, b) <- groups ]
      | Just Refl <- eqT @b @(GRHSs GhcRn E) = go cs (grhssLocalBinds x) ++ guards cs (grhssGRHSs x)
      | Just Refl <- eqT @b @NameSet = []
      | Just Refl <- eqT @b @SrcSpanAnnA = []
      | otherwise = concat (gmapQ (go cs) x)
    -- let !x = ... is worked out in any case
    strict b = or [ case unLoc d of
      PatBind { pat_lhs = L _ BangPat {} } -> True
      FunBind { fun_matches = mg } -> or [ True | L _ m <- unLoc (mg_alts mg), FunRhs { mc_strictness = SrcStrict } <- [m_ctxt m] ]
      _ -> False | d <- bagToList b ]
    rows :: [Cond] -> ExprLStmt GhcRn -> [(Key, [Cond])]
    rows cs st = case st of
      L _ (BindStmt _ (L _ (VarPat _ (L _ r))) from) | L _ (HsVar _ (L _ n)) <- strip from, isValue n -> [((n, Nothing), RowsOf r : cs)]
      _ -> go cs st
    listy = \case { ListComp -> True; MonadComp -> True; _ -> False }
    isLast = \case { L _ LastStmt {} -> True; _ -> False }
    guards :: [Cond] -> [LGRHS GhcRn E] -> [(Key, [Cond])]
    guards _ [] = []
    guards cs (L _ (GRHS _ g b) : r) =
      let gs = [ c | L _ (BodyStmt _ c _ _) <- g ]
      in go cs g ++ go (map (Cond True) gs ++ cs) b ++ guards ([ Cond False c | [c] <- [gs], length g == 1 ] ++ cs) r

-- | What the lets of an expression hold, and what must hold where a name is used
data Known = Known { plains :: [(Name, E)], usesOf :: Name -> [[Cond]] }

-- | let x = e, without parameters and guards
plainLets :: E -> [(Name, E)]
plainLets = go
  where
    go :: forall b. Data b => b -> [(Name, E)]
    go x | Just Refl <- eqT @b @(HsBind GhcRn), FunBind { fun_id = L _ n, fun_matches = mg } <- x, [L _ m] <- unLoc (mg_alts mg), null (m_pats m)
         , GRHSs _ [L _ (GRHS _ [] e)] (EmptyLocalBinds _) <- m_grhss m = (n, e) : go e
         | Just Refl <- eqT @b @NameSet = []
         | Just Refl <- eqT @b @SrcSpanAnnA = []
         | otherwise = concat (gmapQ go x)

-- | Can this hold at all? What state decides, can. The server works the rest out before it sends a value.
possible :: Env -> Known -> SrcSpanAnnA -> Cond -> TcM E
possible env known0 l start = do
  left <- liftIO (newIORef (400 :: Int))
  -- lets of lets of lets, each used twice, would grow without an end. What isn't worked out counts as possible
  let spend k = liftIO (atomicModifyIORef' left (\n -> (n - 1, n > 0))) >>= \ok -> if ok then k else pure yes'
  cond spend (12 :: Int) [] start
  where
    yes' = bool l True
    cond :: (TcM E -> TcM E) -> Int -> [Name] -> Cond -> TcM E
    cond spend deep seen = \case
      Cond p c -> spend (go deep p c)
      RowsOf _ -> pure yes'
      Needed ns
        | deep == 0 || any (`elem` seen) ns -> pure yes'
        | uses <- distinct (concatMap known0.usesOf ns) -> if any (all isMark) uses then pure yes'
            else disj l <$> mapM (fmap (conj l) . mapM (cond spend (deep - 1) (ns ++ seen)) . reverse) uses
      Pat s m | here' s, GRHSs {} <- m_grhss (unLoc m) -> do
                  s' <- serverE env s
                  let L ml mt = m
                      yes = L ml mt { m_grhss = GRHSs (grhssExt (m_grhss mt)) [ L gl (GRHS gx [] yes') | L gl (GRHS gx _ _) <- take 1 (grhssGRHSs (m_grhss mt)) ] (EmptyLocalBinds noExtField) }
                      no = mkSimpleMatch CaseAlt [noLocA (WildPat noExtField)] (bool l False)
                  pure (L l (HsPar noExtField (L l (HsCase CaseAlt s' (mkMatchGroup (Generated OtherExpansion DoPmc) (noLocA [yes, no]))))))
              | otherwise -> pure yes'
    isMark = \case { RowsOf _ -> True; _ -> False }
    -- the same conditions once, by where they stand
    distinct uses = Map.elems (Map.fromList [ (maybe (Left i) Right (mapM place cs), cs) | (i, cs) <- zip [0 :: Int ..] uses ])
    place = \case
      Cond p c | RealSrcSpan at _ <- getLocA c -> Just (show p ++ show at)
      Pat _ m | RealSrcSpan at _ <- getLocA m -> Just ("case" ++ show at)
      Needed ns -> Just (concatMap (\n -> show (getKey (nameUnique n)) ++ " ") ns)
      RowsOf _ -> Just ""
      _ -> Nothing
    here' c = not (moves env c) && all here (used c)
    here n = isJust (nameModule_maybe n) || n `elemNameSet` env.values || isJust (letOf env n)
    go :: Int -> Bool -> E -> TcM E
    go deep p c = case strip c of
      L _ (OpApp _ a o b)
        | isBase ["&&"] o -> (\x y -> if p then conj l [x, y] else disj l [x, y]) <$> go deep p a <*> go deep p b
        | isBase ["||"] o -> (\x y -> if p then disj l [x, y] else conj l [x, y]) <$> go deep p a <*> go deep p b
        | isBase ["==", "/="] o, Just (t, a') <- truth a b -> go deep (p == (t == isBase ["=="] o)) a'
      L _ (HsApp _ f a) | isBase ["not"] f -> go deep (not p) a
      L _ (HsIf _ q a b) | deep > 0 -> do
        [y, a', n, b'] <- sequence [go (deep - 1) True q, go (deep - 1) p a, go (deep - 1) False q, go (deep - 1) p b]
        pure (disj l [conj l [y, a'], conj l [n, b']])
      L _ (HsVar _ (L _ n)) | not (here' c), deep > 0, Just d <- lookup n known0.plains -> go (deep - 1) p d
      _ | not (here' c) -> pure yes'
        | p -> par <$> serverE env c
        | otherwise -> (\c' -> L l (HsPar noExtField (L l (HsIf noExtField c' (bool l False) (bool l True))))) <$> serverE env c
    truth a b = case (isBool a, isBool b) of { (Just t, _) -> Just (t, b); (_, Just t) -> Just (t, a); _ -> Nothing }
    isBool e = case strip e of { L _ (HsVar _ (L _ n)) | n == getName trueDataCon -> Just True | n == getName falseDataCon -> Just False; _ -> Nothing }

-- | Code that runs in the browser: a function with -- @Rpc is asked over the network there
browser :: Data a => Env -> a -> TcM a
browser env = walk one
  where
    one ex = case ex of
      HsVar _ (L _ n) | n `elemNameSet` env.states -> Just (unLoc . (`app` [var noSrcSpanA n]) <$> fnE env noSrcSpanA "readState")
      OpApp t s@(L _ (HsVar _ (L _ n))) o r
        | n `elemNameSet` env.states, isL assigns o -> Just $ do
            r' <- browser env r
            o' <- if isL ["=:"] o && isJust (rpc r) then fnE env (getLoc o) "<~" else pure o
            pure (OpApp t s o' r')
      e | Just (n, as) <- rpc (noLocA e) -> Just (ask n as)
      e | (h, as@(_ : _)) <- spine (noLocA e), L l (HsVar _ (L _ f)) <- h, length as == takes f, ns@(_ : _) <- keep as -> Just (unLoc <$> snapshot l ns h as)
      HsDo t fl@(DoExpr _) (L l ss) | any acts ss -> Just (HsDo t fl . L l <$> mapM stmt ss)
      _ | isRpcName ex -> Nothing
      _ -> Nothing
    -- move drag 0, where move changes drag before it uses its first value: it gets what drag was when it was called
    takes f = case letOf env f of
      Just b | b.acting, [L _ FunBind { fun_id = L _ f', fun_matches = mg }] <- bagToList (snd b.group), f' == f, L _ m : _ <- unLoc (mg_alts mg) -> length (m_pats m)
             | otherwise -> -1
      Nothing -> fromMaybe (-1) (Map.lookup (modOf f, occ f) env.info.handlers)
    keep as | us <- used as, any (\n -> any (`is` n) assigns || maybe False acting (letOf env n)) us = []
            | otherwise = [ n | n <- used as, n `elemNameSet` env.states || maybe False (\b -> b.moving && not (isFunction b)) (letOf env n) ]
    isFunction b = or [ any (\(L _ m) -> not (null (m_pats m))) (unLoc (mg_alts (fun_matches f))) | L _ f@FunBind {} <- bagToList (snd b.group) ]
    snapshot l ns h as = do
      as' <- mapM (browser (addValues ns env { states = delListFromNameSet env.states ns, lets = filter (not . any (`elem` ns) . binders) env.lets })) as
      k <- fnE env l "now"
      foldM (\b n -> do { v <- browser env (var l n); pure (app (var l bindMName) [app k [v], lam l [n] b]) }) (app h as') ns
    isRpcName _ = False
    rpc e = case spine e of
      (h, [a]) | isL ["call"] h -> rpc a
      (L _ (HsVar _ (L _ n)), as) | Map.member (modOf n, occ n) env.info.rpcs -> Just (n, as)
      _ -> Nothing
    ask n as = do
      as' <- mapM (browser env) as
      -- forM_ ids remove: what is still to come is awaited
      let more = max (length as) (Map.findWithDefault 0 (modOf n, occ n) env.info.rpcs)
      ns <- forM [1 .. more] (\i -> fresh ("a" ++ show i))
      let l = noSrcSpanA
      f <- fnE env l "callAs"
      w <- fnE env l "wire"
      pure (unLoc (app (lam l ns (app f [app (var l n) (map (var l) ns), str l (modOf n ++ "." ++ occ n), list l [ app w [var l x] | x <- ns ]])) as'))
    -- a do that acts in the browser: a let there keeps what state is at that moment
    acts (L _ s) = case s of
      BodyStmt _ b _ _ -> act b
      BindStmt _ _ b -> act b
      LastStmt _ b _ _ -> act b
      _ -> False
    act b = isJust (rpc b) || case strip b of
      L _ (OpApp _ _ o _) | isL assigns o -> True
      L _ (HsIf _ _ p q) -> act p || act q
      b' -> any (\n -> modOf n == "Lyn.Browser") (used (fst (spine b')))
    stmt st@(L l s) = case s of
      LetStmt _ (HsValBinds _ (XValBindsLR (NValBinds [(NonRecursive, bs)] []))) | [L _ f@FunBind { fun_id = n }] <- bagToList bs
        , [L _ m] <- unLoc (mg_alts (fun_matches f)), null (m_pats m), GRHSs _ [L _ (GRHS _ [] b)] (EmptyLocalBinds _) <- m_grhss m, any (`elemNameSet` env.states) (used b) -> do
            b' <- browser env b
            k <- fnE env (getLoc b) "now"
            pure (L l (BindStmt (XBindStmtRn (mkRnSyntaxExpr bindMName) Nothing) (noLocA (VarPat noExtField n)) (app k [b'])))
      _ -> walk one st

_unused :: ()
_unused = const () (partition @Int, sortOn @Int @Int)
