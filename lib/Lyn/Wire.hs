{-# LANGUAGE UndecidableInstances, NoPolyKinds #-}
-- | Values that travel: to the browser and back, into a job, out of the database. Lyn writes the instance for every
-- data type of a .lynh file; in another module: @data Item = Item {...} deriving (Generic, Wire)@.
module Lyn.Wire
  ( Wire (..), wireText, GWire, Rec (..), snake
  ) where

import Data.Char (isDigit, isUpper, toLower)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as T
import GHC.Generics
import Lyn.Json

class Wire a where
  toWire :: a -> Json
  default toWire :: (Generic a, GWire (Rep a)) => a -> Json
  toWire = gTo . from

  fromWire :: Json -> Either Text a
  default fromWire :: (Generic a, GWire (Rep a)) => Json -> Either Text a
  fromWire j = to <$> gFrom j

  -- | A list of these: a list of 'Char' is a text
  toWires :: [a] -> Json
  toWires = JList . map toWire
  fromWires :: Json -> Either Text [a]
  fromWires = \case
    JList xs -> traverse fromWire xs
    j -> Left ("a list is needed, not " <> what j)

  -- | Is null one of its values? Then 'Just' has to be written around it.
  hasNull :: Proxy a -> Bool
  hasNull _ = False
  -- Is it always a text, so that it can be the name of a field?
  isName :: Proxy a -> Bool
  isName _ = False

what :: Json -> Text
what = \case
  JNull -> "nothing"
  JBool _ -> "true or false"
  JInt _ -> "a number"
  JNum _ -> "a number"
  JText t -> "the text " <> T.take 40 (encodeText (JText t))
  JList _ -> "a list"
  JObject _ -> "an object"

wireText :: Wire a => a -> Text
wireText = encodeText . toWire

safeInt :: Integer -> Json
safeInt n | abs n <= 9007199254740991 = JInt n
          | otherwise = JText (T.pack (show n))

wholeNumber :: Json -> Either Text Integer
wholeNumber = \case
  JInt n -> Right n
  JNum d | d == fromInteger (truncate d) -> Right (truncate d)
  JText t | (s, ds) <- T.span (== '-') (T.strip t), T.length s <= 1, not (T.null ds), T.length ds <= 400, T.all isDigit ds
          , Right (n, _) <- T.decimal ds -> Right (if T.null s then n else negate n)
  j -> Left ("a whole number is needed, not " <> what j)

instance Wire Int where
  toWire = safeInt . toInteger
  fromWire j = do
    n <- wholeNumber j
    if n < toInteger (minBound :: Int) || n > toInteger (maxBound :: Int) then Left "this number is too large" else Right (fromInteger n)
instance Wire Int64 where
  toWire = safeInt . toInteger
  fromWire j = (fromIntegral :: Int -> Int64) <$> fromWire j
instance Wire Integer where
  toWire = safeInt
  fromWire = wholeNumber
instance Wire Double where
  toWire d | isNaN d = JText "NaN"
           | isInfinite d = JText (if d > 0 then "Infinity" else "-Infinity")
           | isNegativeZero d = JText "-0"
           | otherwise = JNum d
  fromWire = \case
    JNum d -> Right d
    JInt n -> Right (fromInteger n)
    JText "NaN" -> Right (0 / 0)
    JText "Infinity" -> Right (1 / 0)
    JText "-Infinity" -> Right (-1 / 0)
    JText "-0" -> Right (-0.0)
    JText t | Right (d, "") <- T.signed T.double (T.strip t) -> Right d
    j -> Left ("a number is needed, not " <> what j)
instance Wire Bool where
  toWire = JBool
  fromWire = \case
    JBool b -> Right b
    JInt 0 -> Right False -- SQLite has no other
    JInt 1 -> Right True
    JText "true" -> Right True
    JText "false" -> Right False
    j -> Left ("true or false is needed, not " <> what j)
instance Wire Text where
  toWire = JText
  fromWire = \case
    JText t -> Right t
    j -> Left ("a text is needed, not " <> what j)
  isName _ = True
instance Wire Char where
  toWire = JText . T.singleton
  fromWire = \case
    JText t | [c] <- T.unpack t -> Right c
    j -> Left ("one character is needed, not " <> what j)
  toWires = JText . T.pack
  fromWires j = T.unpack <$> fromWire j
instance Wire () where
  toWire _ = JNull
  fromWire _ = Right ()
  hasNull _ = True
instance Wire Json where
  toWire = id
  fromWire = Right
  hasNull _ = True

instance Wire a => Wire [a] where
  toWire = toWires
  fromWire = fromWires
instance Wire a => Wire (NonEmpty a) where
  toWire (x :| xs) = toWires (x : xs)
  fromWire j = fromWires j >>= \case { x : xs -> Right (x :| xs); [] -> Left "a list with something in it is needed" }
instance Wire a => Wire (Maybe a) where
  toWire Nothing = JNull
  toWire (Just a) | hasNull (Proxy :: Proxy a) = JList [toWire a]
                  | otherwise = toWire a
  fromWire JNull = Right Nothing
  fromWire j | hasNull (Proxy :: Proxy a) = case j of
                 JList [x] -> Just <$> fromWire x
                 _ -> Left "a list with one value is needed"
             | otherwise = Just <$> fromWire j
  hasNull _ = True
instance (Wire a, Wire b) => Wire (Either a b) where
  toWire = JObject . \case { Left a -> [("Left", toWire a)]; Right b -> [("Right", toWire b)] }
  fromWire = \case
    JObject [("Left", a)] -> Left <$> fromWire a
    JObject [("Right", b)] -> Right <$> fromWire b
    j -> Prelude.Left ("Left or Right is needed, not " <> what j)
instance (Wire a, Wire b) => Wire (a, b) where
  toWire (a, b) = JList [toWire a, toWire b]
  fromWire = \case { JList [a, b] -> (,) <$> fromWire a <*> fromWire b; j -> Left ("two values are needed, not " <> what j) }
instance (Wire a, Wire b, Wire c) => Wire (a, b, c) where
  toWire (a, b, c) = JList [toWire a, toWire b, toWire c]
  fromWire = \case { JList [a, b, c] -> (,,) <$> fromWire a <*> fromWire b <*> fromWire c; j -> Left ("three values are needed, not " <> what j) }
instance (Wire a, Wire b, Wire c, Wire d) => Wire (a, b, c, d) where
  toWire (a, b, c, d) = JList [toWire a, toWire b, toWire c, toWire d]
  fromWire = \case { JList [a, b, c, d] -> (,,,) <$> fromWire a <*> fromWire b <*> fromWire c <*> fromWire d; j -> Left ("four values are needed, not " <> what j) }
instance (Ord k, Wire k, Wire v) => Wire (Map k v) where
  toWire m | isName (Proxy :: Proxy k) = JObject [(k, toWire v) | (k', v) <- Map.toAscList m, JText k <- [toWire k']]
           | otherwise = JList [JList [toWire k, toWire v] | (k, v) <- Map.toAscList m]
  fromWire = \case
    JObject l | isName (Proxy :: Proxy k) -> Map.fromList <$> mapM (\(k, v) -> (,) <$> fromWire (JText k) <*> fromWire v) l
    j -> Map.fromList <$> fromWire j
instance (Ord a, Wire a) => Wire (Set a) where
  toWire = JList . map toWire . Set.toAscList
  fromWire j = Set.fromList <$> fromWire j

-- | A type of the app, by its shape. A record is an object; a constructor without fields is its name; of several
-- constructors each is an object with the key "tag"; a constructor with one field that has no name is that field.
class GWire f where
  gTo :: f p -> Json
  gFrom :: Json -> Either Text (f p)

data Rec = Fields [(Text, Json)] | Plain [Json]

class GCon f where
  nameOf :: f p -> Text
  conRec :: f p -> Rec
  conNames :: Proxy f -> [(Text, Int)]
  conBuild :: Text -> Rec -> Either Text (f p)

class GProd f where
  prodTo :: f p -> [(Text, Json)]
  prodFrom :: Bool -> [(Text, Json)] -> [Json] -> Either Text (f p, [Json])
  prodSize :: Proxy f -> Int

instance (GCon f) => GWire (D1 c f) where
  gTo (M1 x) = case (conNames (Proxy :: Proxy f), conRec x) of
    ([_], Fields fs) -> JObject fs
    ([_], Plain [v]) -> v
    ([_], Plain vs) -> JList vs
    (_, _) | allBare -> JText (nameOf x)
    (_, Fields fs) -> JObject (("tag", JText (nameOf x)) : fs)
    (_, Plain vs) -> JObject (("tag", JText (nameOf x)) : [("args", JList vs) | not (null vs)])
    where allBare = all ((== 0) . snd) (conNames (Proxy :: Proxy f))
  gFrom j = M1 <$> case conNames (Proxy :: Proxy f) of
    [(n, size)] -> case j of
      JObject fs -> conBuild n (Fields fs)
      _ | size == 1 -> conBuild n (Plain [j])
      JList vs -> conBuild n (Plain vs)
      JText t | size == 0, t == n -> conBuild n (Plain [])
      _ -> Left (n <> " is needed, not " <> what j)
    cons | all ((== 0) . snd) cons -> case j of
             JText t | t `elem` map fst cons -> conBuild t (Plain [])
             _ -> Left (T.intercalate ", " (map fst cons) <> " is needed, not " <> what j)
         | JObject fs <- j, Just (JText t) <- lookup "tag" fs, t `elem` map fst cons ->
             conBuild t (case lookup "args" fs of { Just (JList vs) -> Plain vs; _ -> Fields fs })
         | otherwise -> Left ("one of " <> T.intercalate ", " (map fst cons) <> " is needed, not " <> what j)

instance (GCon f, GCon g) => GCon (f :+: g) where
  nameOf = \case { L1 a -> nameOf a; R1 b -> nameOf b }
  conRec = \case { L1 a -> conRec a; R1 b -> conRec b }
  conNames _ = conNames (Proxy :: Proxy f) ++ conNames (Proxy :: Proxy g)
  conBuild n r | n `elem` map fst (conNames (Proxy :: Proxy f)) = L1 <$> conBuild n r
               | otherwise = R1 <$> conBuild n r

instance (Constructor c, GProd f) => GCon (C1 c f) where
  nameOf = T.pack . filter (`notElem` ("()" :: String)) . conName
  conRec m@(M1 x) | conIsRecord m = Fields (prodTo x)
                  | otherwise = Plain (map snd (prodTo x))
  conNames _ = [(nameOf (undefined :: C1 c f ()), prodSize (Proxy :: Proxy f))]
  conBuild _ r = M1 . fst <$> case r of
    Fields fs -> prodFrom True fs []
    Plain vs | length vs == prodSize (Proxy :: Proxy f) -> prodFrom False [] vs
             | otherwise -> Left "another number of values is needed"

instance GProd U1 where
  prodTo _ = []
  prodFrom _ _ vs = Right (U1, vs)
  prodSize _ = 0
instance (GProd f, GProd g) => GProd (f :*: g) where
  prodTo (a :*: b) = prodTo a ++ prodTo b
  prodFrom named fs vs = do
    (a, vs1) <- prodFrom named fs vs
    (b, vs2) <- prodFrom named fs vs1
    Right (a :*: b, vs2)
  prodSize _ = prodSize (Proxy :: Proxy f) + prodSize (Proxy :: Proxy g)
instance (Selector s, Wire a) => GProd (S1 s (K1 i a)) where
  prodTo m@(M1 (K1 a)) = [(T.pack (selName m), toWire a)]
  prodFrom named fs vs
    | named = let v = maybe JNull id (pick (T.pack name)) in case fromWire v of
        Right a -> Right (M1 (K1 a), vs)
        Left e -> Left (T.pack name <> ": " <> e)
    | v : rest <- vs = (\a -> (M1 (K1 a), rest)) <$> fromWire v
    | otherwise = Left "a value is missing"
    where name = selName (undefined :: S1 s (K1 i a) ())
          pick n = case lookup n fs of { Just v -> Just v; Nothing -> lookup (snake n) fs }
  prodSize _ = 1

-- | itemName -> item_name: a column of the database finds its field
snake :: Text -> Text
snake = T.concatMap (\c -> if isUpper c then T.pack ['_', toLower c] else T.singleton c)
