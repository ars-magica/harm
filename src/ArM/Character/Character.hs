{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Character.Character
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Types to represent Characters and functions for advancement.
--
-- This module contains exports the types to process characters and 
-- advancement, including persistence in JSON and advancement.
--
-- Character advancement is divided conceptually into CharGen (pre-game advancement)
-- and in-game advancement.  Functions that are specific for one or the other requires
-- the import of
-- + `ArM.Character.CharGen` for character generation
-- + `ArM.Character.InGame` for in-game ddvancement
--
--
-----------------------------------------------------------------------------
module ArM.Character.Character (
                          applyAdvancement 
                          -- * Aging
                          , charAgingBonusList
                          , charAgingBonus
                          , charAgingBonusAt
                          -- * Convenience Functions
                          , module ArM.Character.CharacterSheet
                          ) where

import Data.Maybe 

import ArM.Types.Advancement
import ArM.Character.CharacterSheet
import ArM.Story
import ArM.Trait
import ArM.Helper
import ArM.Types.Harm

charAgingBonus :: Character -> Int
charAgingBonus c = charAgingBonusAt c (age c)

-- | The character's aging roll bonus at a given age [ArM]:
-- the age divided by ten, rounding up, less the modifiers from
-- the Longevity Ritual, personal bonuses, living conditions, and
-- the health of the laboratory.
--
-- The bonus is the modifier added to the stress die of an aging
-- roll;  the age is given as an argument so that the bonus can be
-- computed for a hypothetical age, e.g. when aging rolls are made
-- for each of several years covered by one advancement.
charAgingBonusAt :: Character -> Int -> Int
charAgingBonusAt c a = a // 10 - sum ( map snd (charAgingBonusList c) )

charAgingBonusList :: Character -> [ (String,Int) ]
charAgingBonusList c = [ ( "Longevity Ritual", af longevityRitual )
                       , ( "Personal Bonus", af agingRollBonus )
                       , ( "Living Conditions", cv )
                       , ( "Lab Health Bonus", lh )
                       ]
    where cv = 0 -- Covenant living condition
          lh = (`div`2) $ fromMaybe 0 $ fmap health (characterLab c) -- lab health bonus
          af f = fromMaybe 0 $ fmap f $ ageObject c       -- get stat from ageobject


-- | Apply advancement
-- This function is generic, and used for both chargen and ingame 
-- advancement.  The Augmented Advancement has to be prepared differently,
-- using either `prepareAdvancement` or `prepareCharGen`.
-- Validation messages for trait changes that could not be applied
-- are added to the advancement.
applyAdvancement :: Augmented Advancement
                 -> Character
                 -> (Augmented Advancement,Character)
applyAdvancement a cs = (a',cs')
    where cs' = cs { charTime = season a, traits = new }
          a' = addValidation (vs1 ++ vs2) a
          (new, vs2) = advanceTraitList change tmp
          (tmp, vs1) = advanceTraitList inferred old
          change = sortTraits $ changes $ explicitAdv a
          inferred = sortTraits $ changes $ inferredAdv a
          old = sortTraits $ traits cs

