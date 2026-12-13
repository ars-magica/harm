{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Test.StoryObject
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer   :  hg+gamer@schaathun.net
--
-- Description :  Tests for the free-text merge semantics defined by
-- the StoryObject class.
--
-- The 'addNarratives' and 'addComments' methods define how the
-- free text of a change merges into the text a trait already
-- carries:  the new texts come first, in order, before the old
-- ones.  The properties pin this order for every type that is
-- merged when a trait is advanced;  abilities and virtues, which
-- ignore the free text of a change, are not merged and not tested
-- here.
--
-----------------------------------------------------------------------------
module Test.StoryObject ( storyObjectTests ) where

import Test.QuickCheck

import ArM.Story ( StoryObject(..) )
import ArM.Trait

-- |
-- = Merge Order of the Free Text

-- | The narrative and comment of a possession change come before
-- the text the item already carries.
prop_mergePossession :: [ String ] -> [ String ] -> Bool
prop_mergePossession ns cs
    =    narrative (addNarratives ns x) == ns ++ narrative x
      && comment  (addComments  cs x) == cs ++ comment  x
    where x = defaultPossession { itemDescription = ["old"]
                                , itemComment = ["old"] }

-- | The free text of a spell change goes to the character's own
-- text on the trait, in the same order.
prop_mergeSpell :: [ String ] -> [ String ] -> Bool
prop_mergeSpell ns cs
    =    narrative (addNarratives ns x) == ns ++ narrative x
      && comment  (addComments  cs x) == cs ++ comment  x
    where x = Spell { spellName = "S", spellTeFo = "CrCo"
                    , spellLevel = 5, spellXP = 0
                    , masteryScore = 0, spellExcessXP = 0
                    , spellMultiplier = 1, masteryOptions = []
                    , spellCastingScore = Nothing
                    , spellNarrative = ["old"]
                    , spellTComment = ["old"]
                    , spellTRecord = Nothing }

-- | The free text of a lab change is added in the same order.
prop_mergeLab :: [ String ] -> [ String ] -> Bool
prop_mergeLab ns cs
    =    narrative (addNarratives ns x) == ns ++ narrative x
      && comment  (addComments  cs x) == cs ++ comment  x
    where x = Lab { labName = "L", labDescription = ["old"]
                  , labComment = ["old"], labState = defaultLabState }

-- | The comment of an aging change is added before the comment the
-- age trait already carries;  the age has no narrative.
prop_mergeAge :: [ String ] -> Bool
prop_mergeAge cs = comment (addComments cs x) == cs ++ comment x
    where x = Age { ageYears = 40, apparentYounger = 0, ageLimit = 35
                  , longevityRitual = 0, agingRollBonus = 0
                  , ageComment = ["old"] }


-- | All properties of this module, as named test cases.
storyObjectTests :: [ ( String, Property ) ]
storyObjectTests =
    [ ("possessions merge free text new first", property prop_mergePossession)
    , ("spells merge free text new first", property prop_mergeSpell)
    , ("labs merge free text new first", property prop_mergeLab)
    , ("age merges comment new first", property prop_mergeAge)
    ]
