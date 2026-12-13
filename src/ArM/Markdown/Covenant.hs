-- The HOutput instances in this module are deliberate orphans: the
-- class lives in ArM.Markdown.Output and the types in ArM.Types.*, and
-- this module is where the rendering of this domain belongs.
{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.Covenant
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  'HOutput' instances and helpers for covenants.
--
-----------------------------------------------------------------------------
module ArM.Markdown.Covenant () where

import Data.HList
import ArM.Markdown.Output
import ArM.Markdown.HList
import ArM.Markdown.Traits
import ArM.Markdown.Possession
import ArM.Sheet.Library
import ArM.Trait
import ArM.Types.Harm
import ArM.Story
import ArM.Saga
import ArM.Helper
import Control.Monad.State.Lazy

instance HOutput Covenant where
    printH cov = printCovenant cov Nothing
    printS cov = get >>= f cov >>= return . printCovenant cov
        where f x saga = return $ Just $ indexH "Characters" $ covenFolk saga x

-- | Render the covenant.
--
-- If the calling function has access to the `Saga`, the list of covenfolk
-- can be rendered with reference to characters from the database.
-- If not, Nothing may be passed.
printCovenant :: Covenant     -- ^ The covenant
              -> Maybe HList  -- ^ List of covenfolk or Nothing
              -> Maybe HList  -- ^ Rendered output
printCovenant cov idx = Just $ HList ( "# " ++ (name cov ) ) $ filterNothing
        [ jhlist ""
        , printH $ covenantConcept cov
        , hheader ( "## Updated " ++ (show $ season cov) )
        , idx
        , reputationsH cov
        , specH $ filter isStaff $ possessions cov
        , jhlist ""
        , jhlist (bullet $ pagesLink $ stateName $ getLibrary cov)
        , Just $ listVFH "### Boons and Hooks" $ boonhook cov
        , jhlist ""
        , Just $ listPossessionsH $ possessions cov
        ]
       where specH = fmap indentList . printPossessionsH "Other covenfolk"

-- | Render the reputations of the covenant in the style of the
-- character sheet.
reputationsH :: Covenant -> Maybe HList
reputationsH cov | null rs = Nothing
                 | otherwise = jhlist $ bullet "**Reputations:** " ++ commaList rs
   where rs = reputations cov
instance HOutput CovenantConcept where
    printH cc = Just $ HList "" $ hs1:hs2:hs
      where hs = ( map hlist . map bullet . covconceptHelper ) cc
            hs1 = paragraphsH $ map italic $ narrative cc
            hs2 = paragraphsH $ comment cc

-- | Render some of the details for a `CovenantConcept`
covconceptHelper :: CovenantConcept -> [ String ]
covconceptHelper cc = filterNothing
   [ covConcept cc
   , fmap ( ("**Founded** "++) . show ) (covFounded cc)
   , fmap  ("**Appearance** "++)  (covAppearance cc)
   ]
