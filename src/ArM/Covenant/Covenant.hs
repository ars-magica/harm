{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Covenant.Covenant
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
module ArM.Covenant.Covenant (
          covGen
         , stepCovState
         , stepCovenFolk
         , stepBH
         , stepTraits
         , stepLabs
         , stepReputation
         , prestigeRep
         , addReputation
         , stepPossessions
       ) where

import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Covenant.Validation
import ArM.Trait
import ArM.Story
import ArM.Helper
import Data.List

-- ** Covenant Generation and Advancement

-- | Apply the covenant design and advance the covenant to Game Start.
covGen :: Covenant -> Covenant
covGen cov = foldl genStep cov' as
   where as = covenantDesign cov
         cov' = cov { covenantDesign = [] }

-- | Apply one CovAdvancement object to the `Covenant`.
-- This is the same for pre-game and in-game advancement.
stepCovState :: Covenant -> CovAdvancement -> Covenant
stepCovState st adv = stepBH adv $ stepPossessions adv $ stepLabs adv
                    $ stepTraits adv $ stepReputation adv
                    $ stepCovenFolk adv st

-- | Apply one pre-game CovAdvancement to the `Covenant`.
-- This is an auxiliary for `covGen`.
genStep :: Covenant -> CovAdvancement -> Covenant
genStep cov adv = f cov'
   where cov' = stepCovState cov adv
         -- the entry is validated against the covenant as it is
         -- after the entry is applied
         aa = covAddValidation cov' $ Adv adv noCovAdvancement []
         f x = x { covenantPregame = aa:covenantPregame x }

-- | Advance the `covenfolk` attribute of the `Covenant`.
stepCovenFolk :: CovAdvancement -> Covenant -> Covenant
stepCovenFolk aa st = st { covenFolkID = cid }
   where cid1 = sort $ joining aa ++ covenFolkID st 
         cid = cid1 -= ( sort $ leaving aa )

-- | Update boons and hooks
stepBH :: CovAdvancement -> Covenant -> Covenant
stepBH aa st = st { boonhook = mergeBH bh1 bh2 }
   where bh1 = sort $ boonhook st 
         bh2 = sort $ bhChanges aa

-- | merge the new and the old list of boons and hooks.
-- Auxiliary for `stepBH`.
mergeBH :: [VF] -> [VF] -> [VF]
mergeBH [] xs = xs
mergeBH xs [] = xs
mergeBH (x:xs) (y:ys) 
    | traitKey x < traitKey y = x:mergeBH xs (y:ys)
    | traitKey x > traitKey y = y:mergeBH (x:xs) ys
    | n == 0 = mergeBH (x:xs) ys
    | otherwise  = y { vfMultiplicity = n}:mergeBH xs ys
    where n = count x + count y

-- | Advance the `possessions` attribute of the `Covenant`.
stepPossessions :: CovAdvancement -> Covenant -> Covenant
stepPossessions aa st = st { possessions = bid }
   where bid1 = sort $ acquired aa ++ possessions st 
         bid = bid1 -= ( sort $ lost aa )

-- | Advance the `caTraits` attribute of the `Covenant`.  Each trait
-- of the entry adds its score to the covenant's trait of the same
-- name, or establishes the trait if the covenant does not have it.
stepTraits :: CovAdvancement -> Covenant -> Covenant
stepTraits aa st = st { caTraits = foldr addCovTrait (caTraits st)
                                  $ caChanges aa ++ newTraits aa }

-- | Add one trait to a list of traits, summing the score and the
-- excess of traits of the same name.  Auxiliary for `stepTraits`.
addCovTrait :: OtherTrait -> [ OtherTrait ] -> [ OtherTrait ]
addCovTrait x [] = [x]
addCovTrait x (y:ys) | trait x == trait y = mergeOT x y:ys
                     | otherwise = y:addCovTrait x ys
    where mergeOT x' y' = x' { otherScore = otherScore x' + otherScore y'
                             , otherExcess = otherExcess x' + otherExcess y' }

-- | Advance the `reputations` attribute of the `Covenant`.  The
-- Prestige boon gives the covenant a reputation:  a minor one of
-- score 3, a major one of score 9, its content and type given in
-- the detail of the boon [ArM5 DE, Chapter Six].  The boon may be
-- taken several times, for a different group each time, and each
-- taking is written as its own entry.
stepReputation :: CovAdvancement -> Covenant -> Covenant
stepReputation aa st = st { reputations = sort
                          $ foldr addReputation (reputations st) rs }
   where rs = [ prestigeRep vf | vf <- bhChanges aa
                                , vfname vf == "Prestige" ]

-- | The reputation inferred from one Prestige boon.  Auxiliary for
-- `stepReputation`.
prestigeRep :: VF -> Reputation
prestigeRep vf = Reputation { reputationName = nm
                            , repLocale = loc
                            , repXP = 0
                            , repScore = sc
                            , repExcessXP = 0 }
   where (nm,loc) = parseVFDetail (vfDetail vf)
         sc | vfcost vf >= 3 = 9
            | otherwise = 3

-- | Split the detail of a boon into the content and the type, the
-- type given in parentheses at the end:  "famous library
-- (Hermetic)".  Without parentheses, the detail is the content
-- alone and the type is unknown.
parseVFDetail :: String -> ( String, String )
parseVFDetail s = f $ break (== '(') s
   where f (x,'(':y) | not (null y) && last y == ')' = (trim x, trim (init y))
                     | otherwise = (trim s, "--")
         f _ = (trim s, "--")

-- | Add one reputation to a list, summing the scores of
-- reputations of the same content and type.  Auxiliary for
-- `stepReputation`.
addReputation :: Reputation -> [ Reputation ] -> [ Reputation ]
addReputation x [] = [x]
addReputation x (y:ys) | reputationName x == reputationName y
                       && repLocale x == repLocale y
                         = mergeRep x y:ys
                       | otherwise = y:addReputation x ys
    where mergeRep x' y' = x' { repScore = repScore x' + repScore y' }

-- | Advance the `labs` attribute of the `Covenant`.  A lab of the
-- same name is gained only once.
stepLabs :: CovAdvancement -> Covenant -> Covenant
stepLabs aa st = st { labs = sort $ nubBy sameName (newLabs aa ++ labs st) }
   where sameName x y = name x == name y
