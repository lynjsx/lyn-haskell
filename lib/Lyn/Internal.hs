-- | What the compiler writes into the Haskell of a .lynh file. Nothing here is for people.
module Lyn.Internal
  ( module Lyn.Server, Wire (..), Generic, many
  ) where

import GHC.Generics (Generic)
import Lyn.Html
import Lyn.Server
import Lyn.Wire

many :: [Html] -> Html
many = HMany
