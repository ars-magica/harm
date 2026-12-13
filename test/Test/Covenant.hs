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
import ArM.Covenant.Covenant ( prestigeRep, addReputation )
import ArM.Types.Advancement ( Validation(..) )
import ArM.Trait ( VF(..), Reputation(..) )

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

-- |
-- = The Prestige Boon

-- | A boon with a detail, as the Prestige boon carries the content
-- and the type of the reputation.
mkPrestige :: Int -> String -> VF
mkPrestige c d = (mkVF "Prestige" c 1) { vfDetail = d }

-- | Minor Prestige gives the covenant a reputation of score 3,
-- with content and type from the detail [ArM5 DE, Chapter Six].
prop_prestigeMinor :: Bool
prop_prestigeMinor = prestigeRep (mkPrestige 1 "warm welcome (Local)")
    == Reputation "warm welcome" "Local" 0 3 0

-- | Major Prestige gives a reputation of score 9.
prop_prestigeMajor :: Bool
prop_prestigeMajor = prestigeRep (mkPrestige 3 "famous (Hermetic)")
    == Reputation "famous" "Hermetic" 0 9 0

-- | Without a type in parentheses, the detail is the content and
-- the type is unknown.
prop_prestigeNoLocale :: Bool
prop_prestigeNoLocale = prestigeRep (mkPrestige 1 "famous library")
    == Reputation "famous library" "--" 0 3 0

-- | Prestige taken for a different group gives another reputation;
-- taken for the same group again, the scores add.
prop_reputationMerge :: Bool
prop_reputationMerge = rs' == [ Reputation "famous" "Local" 0 6 0
                              , Reputation "famous" "Hermetic" 0 3 0 ]
   where rs' = addReputation (Reputation "famous" "Local" 0 3 0)
                           [ Reputation "famous" "Local" 0 3 0
                           , Reputation "famous" "Hermetic" 0 3 0 ]

-- | All properties of this module, as named test cases.
covenantTests :: [ ( String, Property ) ]
covenantTests =
    [ ("boons and hooks balance", property prop_bhBalance)
    , ("boons and hooks count each taking", property prop_bhMultiplicity)
    , ("boons overspending the hooks is an error", property prop_bhOverspent)
    , ("hooks underspending on boons is an error", property prop_bhUnderspent)
    , ("no boons and hooks to validate", property prop_bhEmpty)
    , ("minor prestige gives reputation 3", property prop_prestigeMinor)
    , ("major prestige gives reputation 9", property prop_prestigeMajor)
    , ("prestige detail without type", property prop_prestigeNoLocale)
    , ("prestige reputations merge by group", property prop_reputationMerge)
    ]
