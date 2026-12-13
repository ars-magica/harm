{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Covenant.Validation
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Types to represent Covenants and functions for advancement.
--
-- Covenants use the `CovAdvancement` type from `ArM.Types.Advancement` with
-- some code shared with characters.  The code to advance a single step, as
-- well as the `covGen` function advancing to Game Start, are included here.
--
-- InGame advancement must be done jointly for all characters and covenants,
-- and this is handled by the `ArM.Advancement` module.
--
-----------------------------------------------------------------------------
module ArM.Covenant.Validation (
          covAddValidation
       , bhValidation
       ) where

import ArM.Types.Harm ( Covenant(..) )
import ArM.Types.Advancement
import ArM.Covenant.CostBP
import ArM.Trait
import ArM.Story ( Countable(..) )
import ArM.Helper

-- | Validate a covenant design entry, given the covenant as it is
-- after the entry is applied.
covAddValidation :: Covenant -> Augmented CovAdvancement -> Augmented CovAdvancement 
covAddValidation cov a =  addValidation ( covGenValidation cov a) a 

covGenValidation :: Covenant -> Augmented CovAdvancement -> [ Validation ]
covGenValidation cov a = filterNothing [ bpValidation bp
                   , lossValidation ls, bhv ]
    where adv = explicitAdv a
          bp = acquired adv
          ls = lost adv
          -- the Boons and Hooks budget is validated whenever the
          -- entry changes it, against the accumulated boons and
          -- hooks of the covenant
          bhv | null (bhChanges adv) = Nothing
              | otherwise = bhValidation (boonhook cov)

lossValidation :: [ Possession ] -> Maybe Validation
lossValidation = f . sum . map costBP 
   where f 0 = Nothing
         f x = Just $ Validated $ "Lost possession for " ++ show x ++ " build points."

bpValidation :: [ Possession ] -> Maybe Validation
bpValidation = f . sum . map costBP 
   where f 0 = Nothing
         f x = Just $ Validated $ "Spent " ++ show x ++ " build points."

-- | Validate the Boons and Hooks budget of a covenant.
--
-- Hooks pay for boons, as flaws pay for virtues on a character:  a
-- minor hook or boon is worth one point and a major one three, and
-- a boon or hook taken several times pays or provides for each
-- taking [ArM5 DE, Chapter Six].  Boons must be paid for by hooks,
-- and the budget must balance exactly, as it does in every
-- published situation of the rules.  A covenant may have hooks
-- without boons, for the stories they bring.
bhValidation :: [ VF ] -> Maybe Validation 
bhValidation vf 
    | bpts == 0 = Nothing
    | hpts + bpts == 0 = Just $ Validated balance
    | hpts + bpts < 0 = Just $ ValidationError ( "Underspent; "
                   ++ show (-hpts) ++ "p hooks against " 
                   ++ show bpts ++ "p boons." ) 
    | otherwise = Just $ ValidationError ( "Overspent; "
                   ++ show bpts ++ "p boons against " 
                   ++ show (-hpts) ++ "p hooks." ) 
   where hooks = filter ( (<0) . vfcost ) vf
         boons = filter ( (>0) . vfcost ) vf
         -- each taking of a boon or hook counts, like the cost of a
         -- virtue taken several times on a character
         pts = ( * ) <$> count <*> vfcost
         hpts = sum $ map pts hooks
         bpts = sum $ map pts boons
         balance = "Hooks and boons balance at " ++ show bpts ++ " points."
