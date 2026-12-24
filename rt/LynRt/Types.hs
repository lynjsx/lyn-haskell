{-# LANGUAGE NoImplicitPrelude, DeriveTraversable #-}
-- | Types whose instances GHC can derive again: the browser's code finds them by the names of the real ones, without the '
module LynRt.Types where
import Prelude hiding (Maybe (..), Either (..), Ordering (..))

data Maybe' a = Nothing | Just a deriving (Eq, Ord, Show, Functor, Foldable, Traversable)
data Either' a b = Left a | Right b deriving (Eq, Ord, Show, Functor, Foldable, Traversable)
data Ordering' = LT | EQ | GT deriving (Eq, Ord, Show, Enum, Bounded)
data Unit' = Unit deriving (Eq, Ord, Bounded)
data Tuple2' a b = T2 a b deriving (Eq, Ord, Bounded, Functor, Foldable, Traversable)
data Tuple3' a b c = T3 a b c deriving (Eq, Ord, Bounded)
data Tuple4' a b c d = T4 a b c d deriving (Eq, Ord)
data Tuple5' a b c d e = T5 a b c d e deriving (Eq, Ord)
data NonEmpty' a = a :| [a] deriving (Eq, Ord, Functor, Foldable)
