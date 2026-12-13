-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Character.Inference
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Infer traits implied by others.
--
-- Only one function is exported: `addInference` which is used for both
-- in-game and chargen advancement. It must be used before all other processing
-- of the advancement, since it transforms an `Advancement` to an
-- `Augmented Advancement`.
--
-----------------------------------------------------------------------------
module ArM.Character.Inference (addInference) where

import ArM.Character.Winter
import ArM.Character.Character
import ArM.Types.Advancement
import ArM.Types.Harm
import ArM.Story
import ArM.Trait
import ArM.Character.Virtues
import ArM.GameRules
import ArM.Helper

import Data.Maybe 
import Data.List 

-- | Infer traits a range of other traits, both from the new advancement
-- and the existing `Character`.
--
-- Currently included
-- 1. Inference of Decrepitude from aging points on characteristics
-- 2. Inference from new Virtues and Flaws
-- 3. Inference from existing Virtues and Flaws
-- 4. Adding duration in years if required, including +1 in Winter.
-- 5. Aging, including
--     + the years covered by the advancement
--     + the totals of the aging rolls
--     + the aging table, i.e. apparent age, aging points on
--       characteristics, and Decrepitude
-- 6. Warping from the Longevity Ritual, one point per year
addInference :: Character -> Advancement -> Augmented Advancement
addInference cs = winterEvents cs . agingInference cs . augmentAdvancement cs 

-- | Make the Augmented Advancement, by making inferences.
augmentAdvancement :: Character -> Advancement -> Augmented Advancement
augmentAdvancement cs a = Adv { explicitAdv = a
                        , inferredAdv = augmentAdvancement' cs a 
                        , validation = []
                        }

-- | Infer traits from other traits, returning an additional, inferred
-- Advancement object, adding also the duration in years, if necessary.
-- 
-- The trait inferences are made by the `inferProtoTraits` function.
augmentAdvancement' :: Character -> Advancement -> Advancement
augmentAdvancement' cs a = defaultAdvancement 
        { changes = inferProtoTraits cs xs
        , advSeason = season a
        , mode = mode a
        , years = yf }
     where xs = changes a
           yf | years a > 0 = years a
              | mode a == CharGen "Apprenticeship" = 15
              | mode a == CharGen "Early Childhood" = 5
              | isWinter $ season a = 1
              | otherwise = 0

-- | Infer additional ProtoTraits from a list of ProtoTrait objects.
-- This includes
-- 1. Inference of Decrepitude from Aging objects
-- 2. Inference from new Virtues and Flaws
-- 3. Inference from existing Virtues and Flaws
inferProtoTraits :: Character -> [ProtoTrait] -> [ProtoTrait]
inferProtoTraits cs xs =  g xs ++ f xs  ++ h xs
     where f =  inferTraits . getVF 
           g =  inferDecrepitude 
           h =   vfInference $ vfList cs 

-- | Complete the aging change of an advancement and apply the
-- aging table [ArM].
--
-- The aging change is created if need be, and the number of years
-- covered by the advancement is entered, so that the character
-- ages even when the change only records the aging roll.  An
-- aging roll is due for every year of age gained:  a character
-- under a Longevity Ritual rolls every year no matter his age,
-- while any other character rolls only for the years past the age
-- limit, 35 by default [ArM].  The rolls are given in the aging change,
-- either as a list of rolls for multi-year advancements, or as a
-- single 'die' or 'roll';  the single roll applies to the last
-- year of the advancement, and the rolls of the list to one year
-- each, counting back.  The total of each roll is inferred from
-- the die and the character's aging roll bonus, unless it is
-- given directly.
--
-- The aging table is applied to each roll.  Apparent age falls
-- behind on totals of 2 or less;  aging points are added to the
-- characteristics named by the table, or, for totals of 10 to 12,
-- to the characteristic chosen by the player;  and the matching
-- Decrepitude points are inferred.
--
-- A crisis, on totals of 13 and 22 or more, calls for aging
-- points sufficient to reach the next level in Decrepitude, in
-- any characteristics [ArM].  The number is computed from the
-- character's Decrepitude and checked against the points recorded
-- by hand on the characteristics.  The crisis die recorded with
-- the roll is required, and the crisis table is applied to it:
-- the total of the crisis roll and its outcome are reported.
-- The crisis spends the Longevity Ritual;  surviving an illness
-- is a matter for the storyguide.
agingInference :: Character -> Augmented Advancement -> Augmented Advancement
agingInference cs ad
  | yr <= 0 = ad
  | otherwise = addValidation (dueVal ++ vals ++ allocVal)
               $ ad { explicitAdv = (explicitAdv ad) { changes = newChanges } }
  where
    yr = years $ contractAdvancement ad

    -- the ages covered by the advancement, and the age limit
    a0 = age cs
    a1 = a0 + yr
    yl = fromMaybe 35 $ fmap ageLimit $ ageObject cs
    -- one roll is due for every year of age gained, if the
    -- character is under a Longevity Ritual, and otherwise one
    -- roll for every year past the age limit [ArM]
    due = length [ () | a <- [a0+1 .. a1], lr > 0 || a > yl ]
    dueVal | due == 0 || n >= due = []
           | otherwise = [ ValidationError $ "Aging roll required for "
                  ++ why ++ " (" ++ show due ++ " due, "
                  ++ show n ++ " given)." ]
      where why | lr > 0 = "each year under the Longevity Ritual"
                | otherwise = "each year past the age limit " ++ show yl

    -- the aging change given in the advancement, if any
    old = [ p | p <- changes (explicitAdv ad), traitKey p == AgeKey ]
    others = [ p | p <- changes (explicitAdv ad), traitKey p /= AgeKey ]
    ag0 = fromMaybe defaultAging $ aging =<< mhead old

    -- the rolls given:  the list of rolls, plus the single roll of
    -- the 'die' and 'roll' fields, which applies to the last year
    legacyRoll = case (agingRollDie ag0, agingRoll ag0) of
        (Nothing, Nothing) -> []
        (d, t) -> [ AgingRoll d t (agingCharacteristic ag0) (crisisDie ag0) ]
    rs = agingRolls ag0 ++ legacyRoll
    n = length rs
    rollAges = [ a1 - n + i | i <- [1 .. n] ]

    -- apply the aging table to each roll;  the Decrepitude score
    -- and points are carried from one roll to the next, so that a
    -- second crisis reaches the level after the first
    (apper, cpts, crisis, vals, rs', decrF) = applyRolls decr0 (zip rs rollAges)
    applyRolls st [] = ( 0, [], False, [], [], st )
    applyRolls st ((r,a):rest) =
        ( ap + ap', cp ++ cp', cr || cr', v ++ vs, r' : rs'', stF )
      where (ap, cp, cr, v, r', st') = oneRoll st r a
            (ap', cp', cr', vs, rs'', stF) = applyRolls st' rest
    oneRoll st r a = case totalOf r a of
        Nothing -> ( 0, [], False
                  , [ ValidationError $ "Aging roll for age " ++ show a
                      ++ " has neither die nor roll." ], r, st )
        Just (t, capped) -> ( agingApparent oc, cp, agingCrisis oc
                  , Validated okmsg : crVals ++ pvs
                  , r { rollTotal = Just t }, st' )
          where oc = agingTable t
                isCrisis = agingCrisis oc
                (cp, pvs)
                  | t >= 10 && t <= 12 = case rollCharacteristic r of
                        Nothing -> ( [], [ ValidationError $
                              "Aging roll " ++ show t ++ " at age " ++ show a
                              ++ ": the characteristic for the aging point is not chosen." ] )
                        Just c -> ( [ (c,1) ], [] )
                  | otherwise = ( agingPointList oc, [] )
                okmsg = "Aging roll " ++ show t
                      ++ " (" ++ showDie (rollDie r) ++ capmsg
                      ++ ") at age " ++ show a ++ "."
                capmsg | capped = ", capped"
                       | otherwise = ""
                showDie (Just d) = show d
                showDie Nothing = "no die"
                -- the crisis:  aging points to reach the next level
                -- in Decrepitude, and a roll on the crisis table [ArM]
                (ds, de) = st
                need | isCrisis = 5 * (ds+1) - de
                     | otherwise = 0
                st' | isCrisis = addDecr need st
                    | otherwise = addDecr (sum $ map snd cp) st
                crVals | not isCrisis = []
                       | otherwise = ValidationWarning crisisMsg : crisisRoll
                crisisMsg = "Crisis at age " ++ show a ++ " (aging roll "
                      ++ show t ++ ")." ++ ritualMsg
                ritualMsg | lr > 0 = "  The Longevity Ritual is spent."
                          | otherwise = ""
                crisisRoll = case rollCrisisDie r of
                    Nothing -> [ ValidationError $ "Crisis at age " ++ show a
                                 ++ ": the crisis die is not recorded." ]
                    Just d -> [ Validated $ "Crisis roll " ++ show c
                                 ++ " (" ++ show d ++ ") at age " ++ show a
                                 ++ ": " ++ crisisTable c ]
                      where c = d + a // 10 + (ds+1)
    -- the total of a roll, with a flag telling whether it was
    -- capped:  the total is given directly, or inferred from the
    -- die and the aging roll bonus of the character at that age
    totalOf r a = case rollTotal r of
        Just t -> Just (t, False)
        Nothing -> fmap (\d -> cap a (d + charAgingBonusAt cs a)) (rollDie r)
    -- a Longevity Ritual caps the roll before the age limit [ArM]
    cap a t | lr > 0 && a <= yl = (min t 9, t > 9)
            | otherwise = (t, False)
    lr = fromMaybe 0 $ fmap longevityRitual $ ageObject cs

    -- the Decrepitude of the character:  score and points [ArM]
    decr0 = maybe (0,0) (\t -> (otherScore t, otherExcess t))
           $ listToMaybe [ x | OtherTraitTrait x <- traits cs
                         , trait x == "Decrepitude" ]
    -- aging points added to the Decrepitude state
    addDecr k (s,e) | k + e < 5*(s+1) = (s, k+e)
                    | otherwise = addDecr (k + e - 5*(s+1)) (s+1, 0)

    -- the aging points recorded by hand on the characteristics,
    -- which are the points the table lets the player place on a
    -- crisis;  the system places every other point itself
    alloc = sum [ fromMaybe 0 (agingPts p) | p <- others
               , CharacteristicKey _ <- [traitKey p] ]
    -- the points the crises call for, computed from the Decrepitude
    -- carried through the rolls less the points placed by the table
    (dsF, deF) = decrF
    neededCrisis = 5 * pyramidScore dsF + deF
                 - (5 * pyramidScore ds0 + de0) - sum (map snd cpts)
    (ds0, de0) = decr0
    -- the recorded points are checked against the table:  they are
    -- required on a crisis, and contradict it on any other roll
    hasRolls = not (null (agingRolls ag0))
            || isJust (agingRollDie ag0) || isJust (agingRoll ag0)
    allocVal | not hasRolls = []
             | crisis && alloc == neededCrisis = []
             | crisis = [ ValidationError $ "The crisis requires "
                  ++ show neededCrisis
                  ++ " aging points, in any characteristics, to reach the next level in Decrepitude; "
                  ++ given ++ " are recorded on the characteristics." ]
             | alloc > 0 = [ ValidationError
                  "Aging points recorded without a crisis on the aging table." ]
             | otherwise = []
      where given | alloc == 0 = "none"
                  | otherwise = show alloc

    -- a crisis spends the Longevity Ritual [ArM]
    longevity' | crisis && lr > 0 && isNothing (longevity ag0) = Just 0
               | otherwise = longevity ag0

    -- the aging points as changes on the characteristics, and the
    -- matching Decrepitude points [ArM]
    cPTs = [ defaultPT { protoTrait = CharacteristicKey c, agingPts = Just k }
           | (c,k) <- accumChar cpts ]
    dPTs = [ defaultPT { protoTrait = OtherTraitKey "Decrepitude", points = Just p }
           | let p = sum (map snd cpts), p > 0 ]
    accumChar xs = [ (c, sum [ k | (c',k) <- xs, c' == c ]) | c <- nub (map fst xs) ]

    -- the aging change with years and the computed rolls entered
    ag' = ag0 { addYears = yr
              , deltaYounger = deltaYounger ag0 + apper
              , longevity = longevity'
              , agingRolls = take (length (agingRolls ag0)) rs'
              , agingRoll = rollTotal =<< mhead (drop (length (agingRolls ag0)) rs')
              }
    newChanges = defaultPT { aging = Just ag' } : others ++ cPTs ++ dPTs

-- |
-- Infer Decrepitude points from aging points on characteristics
inferDecrepitude :: [ ProtoTrait ] -> [ ProtoTrait ]
inferDecrepitude [] = []
inferDecrepitude (x:xs) 
   | apts == 0 = inferDecrepitude xs
   | otherwise = d:inferDecrepitude xs
   where d = defaultPT { protoTrait = OtherTraitKey "Decrepitude",  points = Just apts }
         apts = fromMaybe 0 $ agingPts x


-- | Apply the effects of *Flawless  Magic` to the `ProtoTrait`s.
-- `ProtoTrait`s are added setting `flawless` to `True` for every
-- spell in the input list.
flawlessSpells :: [ProtoTrait] -> [ProtoTrait]
flawlessSpells [] = []
flawlessSpells (x:xs) | isSpell (protoTrait x) = y:ys
                       | otherwise = ys
    where ys = flawlessSpells xs
          y = defaultPT { protoTrait = protoTrait x, flawless = Just True }

-- | Infer prototraits from virtues and flaws.
-- Each virtue/flaw should have a `[ ProtoTrait ] -> [ ProtoTrait ]` function
-- which is applied when the virtue/flaw is found in the `[ VF ]` argument. 
vfInference :: [ VF ] -> [ ProtoTrait ] -> [ ProtoTrait ]
vfInference [] _ = []
vfInference (x:xs) ys
       | vfname x == "Elemental Magic" =  elementalMagic ys ++ vfInference xs ys
       | vfname x == "Flawless Magic" = flawlessSpells ys ++ vfInference xs ys
       | otherwise = vfInference xs ys

-- | Apply the effects of *Elemental Magic` to the `ProtoTrait`s.
elementalMagic :: [ ProtoTrait ] -> [ ProtoTrait ]
elementalMagic [] = [] 
elementalMagic (x:xs) | isEl "Te" x = mk "Ig" x:mk "Au" x:mk "Aq" x:elementalMagic xs
                      | isEl "Ig" x = mk "Te" x:mk "Au" x:mk "Aq" x:elementalMagic xs
                      | isEl "Au" x = mk "Te" x:mk "Ig" x:mk "Aq" x:elementalMagic xs
                      | isEl "Aq" x = mk "Te" x:mk "Ig" x:mk "Au" x:elementalMagic xs
                      | otherwise = elementalMagic xs
  where mk s y = defaultPT { protoTrait = ArtKey s
                   , bonusXP = Just $ xpround $ fromXP (fromMaybe 0 $ xp y) / 2.0
                   }
        isEl s y = protoTrait y == ArtKey s && isJust (xp y)



