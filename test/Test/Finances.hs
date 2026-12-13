{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Test.Finances
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer :  hg+gamer@schaathun.net
--
-- Description :  Tests for the covenant finances.
--
-- The inhabitants are counted in points, and the two worked examples
-- of the rule book [Cov] pin the arithmetic:  the typical starting
-- covenant of Vernus, and the same covenant after ten years of
-- expansion.  The other expenditure items and the cost savings are
-- covered by their formulæ.
--
-----------------------------------------------------------------------------
module Test.Finances ( financeTests ) where

import Test.QuickCheck

import ArM.Helper ( (//) )
import ArM.Covenant.Finances

-- | The covenfolk of a covenant, in points of inhabitants [Cov]:
-- five per magus, three per companion, two per specialist or
-- craftsman, and one per grog or dependent.
folk :: Int -> Int -> Int -> Int -> FolkPoints
folk m c g s = FolkPoints m c g s 0 0 0

-- | Vernus, a typical starting Spring covenant [Cov]:  six magi,
-- four companions, three specialists, and ten grogs, make 58 listed
-- points of inhabitants;  twelve servants and seven teamsters are
-- needed to run the covenant, for a total of 77 points.
prop_vernus_base :: Property
prop_vernus_base = totalInhabitants (folk 30 12 10 6) === 77

-- | The same covenant after ten years of expansion [Cov]:  twenty
-- grogs, six craftsmen, ten dependents, and twenty labourers have
-- been added, for a total of 135 points of inhabitants.
prop_vernus_expanded :: Property
prop_vernus_expanded
    = totalInhabitants ((folk 30 12 30 18) { fpLabourers = 20 }) === 135

-- | One servant is needed for every five points of other
-- covenfolk, and listed servants count towards the need.
prop_servants :: Property
prop_servants = forAll (choose (0, 100)) $ \n ->
    servantsTotal (folk n 0 0 0) === n // 5

-- | More servants than needed are all counted.
prop_servantsListed :: Property
prop_servantsListed = forAll (choose (0, 100)) $ \n ->
    servantsTotal ((folk 5 0 0 0) { fpServants = n })
        === max n 1

-- | One teamster is needed for every ten points of covenfolk.
-- Vernus needs seven teamsters for 70 points of covenfolk.
prop_teamsters :: Property
prop_teamsters = conjoin
    [ teamstersTotal (folk 30 12 10 6) === 7
    , teamstersTotal (folk 100 0 0 0) === 12
    , teamstersTotal noFolk === 0
    ]

-- | Twenty labourers reduce the need for teamsters by four.
prop_teamstersLabourers :: Property
prop_teamstersLabourers
    = teamstersTotal ((folk 30 12 10 6) { fpLabourers = 20 }) === 3

-- | The total counts everybody, listed or needed.
prop_totalCounts :: Property
prop_totalCounts = forAll (choose (0, 100)) $ \n ->
    totalInhabitants (folk n 0 0 0)
        >= n + servantsTotal (folk n 0 0 0)

-- | Weapons and armour cost one pound per 320 points;  a standard
-- outfit for a grog is 32 points, so ten grogs cost one pound.
prop_weaponsArmour :: Property
prop_weaponsArmour = conjoin
    [ weaponsArmourPounds 0 === 0
    , weaponsArmourPounds 1 === 1
    , weaponsArmourPounds 10 === 1
    , weaponsArmourPounds 20 === 2
    ]

-- | Labourers save one pound each, capped at half the provisions,
-- which are five pounds per ten points of inhabitants.
prop_labourerSaving :: Property
prop_labourerSaving = conjoin
    [ labourerSaving 3 25 === 3
    , labourerSaving 20 135 === 20
    , labourerSaving 30 25 === 7
    , labourerSaving 0 25 === 0
    ]

-- | No covenfolk, no inhabitants.
prop_noFolk :: Property
prop_noFolk = totalInhabitants noFolk === 0

financeTests :: [ ( String, Property ) ]
financeTests =
    [ ( "Vernus base covenant has 77 points of inhabitants", prop_vernus_base )
    , ( "Vernus expanded covenant has 135 points of inhabitants", prop_vernus_expanded )
    , ( "One servant needed per five points of covenfolk", prop_servants )
    , ( "Listed servants count towards the need", prop_servantsListed )
    , ( "One teamster needed per ten points of covenfolk", prop_teamsters )
    , ( "Labourers reduce the need for teamsters", prop_teamstersLabourers )
    , ( "The total counts servants and teamsters", prop_totalCounts )
    , ( "Weapons and armour cost one pound per 320 points", prop_weaponsArmour )
    , ( "Labourer savings are capped by the provisions", prop_labourerSaving )
    , ( "A covenant without covenfolk has no inhabitants", prop_noFolk )
    ]
