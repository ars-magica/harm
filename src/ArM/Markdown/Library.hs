-- The HOutput instances in this module are deliberate orphans: the
-- class lives in ArM.Markdown.Output and the types in ArM.Types.*, and
-- this module is where the rendering of this domain belongs.
{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.Library
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net>
--
-- Description :  'HOutput' instance for the covenant library.
--
-----------------------------------------------------------------------------
module ArM.Markdown.Library () where

import Data.HList
import ArM.Markdown.Output
import ArM.Markdown.Traits ()
import ArM.Markdown.HList
import ArM.Sheet.Library
import ArM.Story
import ArM.Helper

-- | Set a header line followed by a bullet list
bulletWithHeaderH :: HOutput a => String -> [a] -> Maybe HList
bulletWithHeaderH _ [] = Nothing
bulletWithHeaderH h xs = Just $ HList h $ filterNothing $ map ( fmap indentList . printH ) xs

instance HOutput Library where
   printH lib = Just $ HList ("# " ++ name lib) $ filterNothing
                       [ Just $ hlist $ bullet ("Updated after " ++ (show $ season lib))
                       , bulletWithHeaderH "## Antologies" (antologies lib )
                       , bulletWithHeaderH "## Arts" (artBooks lib )
                       , bulletWithHeaderH "## Abilities" (abilityBooks lib )
                       , bulletWithHeaderH "## Other works" (otherBooks lib )
                       , bulletWithHeaderH "## Grimoires" (grimoires lib )
                       , bulletWithHeaderH "## Spell lab texts" (spellTexts lib )
                       , bulletWithHeaderH "## Enchantment lab texts" (itemTexts lib )
                       ]
