{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Character.Winter
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Auxiliary functions for character advancement.
--
-- The only function exported is `winterEvents`.
--
-----------------------------------------------------------------------------
module ArM.Character.Winter (winterEvents) where

import ArM.Character.Character
import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Trait

import Data.Maybe

-- | Add the warping caused by the Longevity Ritual for each year
-- the advancement covers [ArM].  A Longevity Ritual is a
-- continuous mystical effect and gives one warping point per
-- year.  Advancements covering no years, like the ordinary
-- in-game seasons, are left unmodified.
winterEvents :: Character             -- ^ Current Character State
             -> Augmented Advancement -- ^ Advancement 
             -> Augmented Advancement -- ^ modified Advancement
winterEvents c a | getLR c <= 0 || yrs <= 0 = a
                 | otherwise = addChange lrWarping a
    where yrs = years $ contractAdvancement a
          lrWarping = defaultPT { protoTrait = OtherTraitKey "Warping"
                                , points = Just yrs
                                , ptComment = [ "from Longevity Ritual" ] }

getLR :: Character -> Int
getLR = fromMaybe 0 . fmap longevityRitual . ageObject


