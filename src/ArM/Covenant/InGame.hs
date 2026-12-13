{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Covenant.InGame
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  In-Game advancement of Covenants.
--
--
-----------------------------------------------------------------------------
module ArM.Covenant.InGame (
          initCovAdvancement
         , noAdvT
         , noAdv
         , cvgCovenFolk
         , cvgStep
       ) where

import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Covenant.Covenant
import ArM.Covenant.Validation ( bhValidation )
import ArM.Saga.Context
import ArM.Story
import ArM.Helper
import ArM.Processing ( addCovenantValidation )
import Data.Maybe

-- | Initialise `Covenant` object for advancement
initCovAdvancement :: SeasonTime -> Covenant -> Covenant
initCovAdvancement t c = c { pastCovAdvancement = x:pastCovAdvancement c
                        , futureCovAdvancement = xs 
                        , covTime = t
                        }
     where (x,xs) = icaHead t $ futureCovAdvancement c

-- | Make initial inferences on the advancement.
-- Currently no inference is made.
icaPrepare :: CovAdvancement -> Augmented CovAdvancement
icaPrepare a = Adv a noCovAdvancement []

-- | Empty augmented advancement object with the given time stamp
noAdvT :: SeasonTime -> Augmented CovAdvancement
noAdvT t = Adv a noCovAdvancement []
   where a = noCovAdvancement { caSeason = t }

-- | Empty augmented advancement object
noAdv :: Augmented CovAdvancement
noAdv = noAdvT NoTime

-- | Take the head off the future advancement if the time is right.
-- An entry for a later season is kept, like 'iaHead' does for
-- characters;  the covenant merely has nothing planned for the
-- current season.
icaHead :: SeasonTime -> [CovAdvancement] -> (Augmented CovAdvancement,[CovAdvancement])
icaHead t [] = (noAdvT t,[])
icaHead t (x:xs) | season x == t = (icaPrepare x,xs)
                | otherwise = (noAdvT t,x:xs)

-- | Get the current contracted advancement being processed.
cvgCurrentAdv :: Covenant -> CovAdvancement
cvgCurrentAdv = contractAdvancement . fromMaybe noAdv . mhead . pastCovAdvancement

-- | Advance covenfolk in the covenant
cvgCovenFolk :: AdvContext -> Covenant -> Covenant
cvgCovenFolk _ c = stepCovenFolk (cvgCurrentAdv c) c

-- | Apply one CovAdvancement object to the `CovenantState`.
-- This is the same for pre-game and in-game advancement.
--
-- The Boons and Hooks budget is validated when the advancement
-- changes it;  see 'bhValidation'.
cvgStep :: AdvContext -> Covenant -> Covenant
cvgStep _ c = f $ stepBH adv $ stepPossessions adv c
          where adv = cvgCurrentAdv c
                f c' | null (bhChanges adv) = c'
                     | otherwise = addCovenantValidation
                         (maybe [] (:[]) (bhValidation (boonhook c'))) c'
