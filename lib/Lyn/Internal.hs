-- | What the compiler writes into the Haskell of a .lynh file. Nothing here is for people.
module Lyn.Internal
  ( module Lyn.Server, Wire (..), Generic, many, withKey
  ) where

import GHC.Generics (Generic)
import Lyn.Html
import Lyn.Server
import Lyn.Wire

withKey :: ToAttr k => k -> Html -> Html
withKey k = HKey (toAttr k)
many :: [Html] -> Html
many = HMany
