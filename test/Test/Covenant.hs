{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Test.Covenant
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer   :  hg+gamer@schaathun.net
--
-- Description :  Tests for the covenant rules, starting with the
-- Boons and Hooks budget.
--
-- Hooks pay for boons, as flaws pay for virtues on a character:  a
-- minor hook or boon is worth one point, a major one three, and the
-- budget must balance exactly [ArM5 DE, Chapter Six].  The published
-- covenant situations of the rules all balance exactly.
--
-----------------------------------------------------------------------------
module Test.Covenant ( covenantTests ) where

import Test.QuickCheck

import ArM.Covenant.Validation ( bhValidation )
import ArM.Types.Advancement ( Validation(..) )
import ArM.Trait ( VF(..) )

-- |
-- = The Boons and Hooks Budget

-- | A boon or hook:  cost and number of times taken.
mkVF :: String -> Int -> Int -> VF
mkVF nm c n = VF { vfname = nm, vfDetail = "", vfcost = c
                 , vfAppliesTo = Nothing, vfMultiplicity = n
                 , vfComment = [], vfNarrative = [] }

-- | A balanced budget is reported with the boon points.
prop_bhBalance :: Bool
prop_bhBalance = bhValidation [ mkVF "Castle" (-3) 1, mkVF "Aura" 1 3 ]
    == Just ( Validated "Hooks and boons balance at 3 points." )

-- | Each taking of a boon counts, so Aura taken twice costs two
-- points.
prop_bhMultiplicity :: Bool
prop_bhMultiplicity = bhValidation [ mkVF "Castle" (-3) 1
                                   , mkVF "Aura" 1 2, mkVF "Edifice" 1 1 ]
    == Just ( Validated "Hooks and boons balance at 3 points." )

-- | More boons than the hooks pay for is an error.
prop_bhOverspent :: Bool
prop_bhOverspent = bhValidation [ mkVF "Hermetic Politics" (-1) 1, mkVF "Aura" 1 2 ]
    == Just ( ValidationError "Overspent; 2p boons against 1p hooks." )

-- | More hooks than the boons use is an error, too;  the published
-- situations of the rules spend all their hook points.
prop_bhUnderspent :: Bool
prop_bhUnderspent = bhValidation [ mkVF "Castle" (-3) 1, mkVF "Aura" 1 1 ]
    == Just ( ValidationError "Underspent; 3p hooks against 1p boons." )

-- | A covenant without boons or hooks has nothing to validate.
prop_bhEmpty :: Bool
prop_bhEmpty = bhValidation [] == Nothing
    && bhValidation [ mkVF "Castle" (-3) 1 ] == Nothing

-- | All properties of this module, as named test cases.
covenantTests :: [ ( String, Property ) ]
covenantTests =
    [ ("boons and hooks balance", property prop_bhBalance)
    , ("boons and hooks count each taking", property prop_bhMultiplicity)
    , ("boons overspending the hooks is an error", property prop_bhOverspent)
    , ("hooks underspending on boons is an error", property prop_bhUnderspent)
    , ("no boons and hooks to validate", property prop_bhEmpty)
    ]
