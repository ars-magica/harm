-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.Output
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The 'HOutput' class for rendering data as 'HList'.
--
-- The 'HOutput' class provides the API to render objects in Markdown
-- using the 'HList' representation.  The instances live in separate
-- modules by domain, and are re-exported by "ArM.Markdown.HOutput":
--
-- + traits and possessions -- "ArM.Markdown.Traits"
-- + advancements -- "ArM.Markdown.Advancements"
-- + characters -- "ArM.Markdown.Character"
-- + covenants -- "ArM.Markdown.Covenant"
-- + libraries -- "ArM.Markdown.Library"
--
-----------------------------------------------------------------------------
module ArM.Markdown.Output (
          HOutput(..)
       ) where

import Data.HList
import ArM.Types.Harm ( Saga )
import ArM.Helper ( filterNothing )
import Control.Monad.State.Lazy

-- | `HOutput` provides the API to render objects in Markdown using the `HList`
-- representation.
class HOutput h where
   -- | Render an object in 'HList' format allowing markdown notation.
   printH :: h -> Maybe HList
   -- | Render an object in 'HList' format allowing markdown notation.
   --
   -- The monadic version gives access to the databases in the `Saga` object
   -- to look up details.
   --
   -- The default implementation ignores the monad and is equivalent to `printH`.
   printS :: h -> State Saga (Maybe HList)
   printS = return . printH

-- * Derived instances

instance HOutput a => HOutput (Maybe a) where
   printH Nothing = Nothing
   printH (Just x) = printH x
instance HOutput a => HOutput [a] where
   printH [] = Nothing
   printH x = Just $ HList "" $ filterNothing $  map printH x
