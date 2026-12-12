-----------------------------------------------------------------------------
-- |
-- Module      :  Test.GameRules
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Tests for "ArM.GameRules".
--
-----------------------------------------------------------------------------
module Test.GameRules ( gameRulesTests ) where

import Test.QuickCheck
import ArM.GameRules

-- | The pyramid score is the sum of the numbers from 1 to n.
prop_pyramidScore :: Property
prop_pyramidScore = forAll (choose (0, 10000 :: Int)) $ \n ->
    pyramidScore n === (sum [1 .. n] :: Int)

-- | A score computed from n requires exactly pyramidScore n XP;
-- scoreFromXP and pyramidScore are mutually inverse.
prop_scoreFromXP_inverse :: Property
prop_scoreFromXP_inverse = forAll (choose (0, 1000 :: Int)) $ \n ->
    (scoreFromXP (pyramidScore n :: Int) :: Int) === n

-- | The XP total is split into a score and a remaining amount of XP,
-- which is non-negative and covers the score exactly five times over.
prop_getAbilityScore :: Property
prop_getAbilityScore = forAll (choose (0, 10 ^ (9 :: Int))) $ \x ->
    let (s, y) = getAbilityScore (Just x) :: (Int, Int)
    in  5 * pyramidScore s + y === x .&&. 0 <= y

-- | A missing XP total is treated as zero.
prop_getAbilityScore_nothing :: Bool
prop_getAbilityScore_nothing =
    getAbilityScore Nothing == (getAbilityScore (Just 0) :: (Int, Int))

gameRulesTests :: [(String, Property)]
gameRulesTests =
    [ ("ArM.GameRules: pyramidScore is the sum 1..n", property prop_pyramidScore)
    , ("ArM.GameRules: scoreFromXP is inverse of pyramidScore", property prop_scoreFromXP_inverse)
    , ("ArM.GameRules: getAbilityScore splits XP into score and remainder", property prop_getAbilityScore)
    , ("ArM.GameRules: getAbilityScore Nothing equals zero XP", property prop_getAbilityScore_nothing)
    ]
