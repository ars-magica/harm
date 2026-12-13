-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Advancement.TraitAdvance
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Advancement of Traits.
--
-- This module applies `ProtoTrait` changes to `Trait` objects.  Each
-- kind of trait has its own advancement rule, `advanceAbility`,
-- `advanceArt`, etc., and `advanceTrait` dispatches to the rule for
-- the kind of trait wrapped in the generic `Trait` type.
--
-- A list of traits `ts` is advanced by a list of prototraits `ps` by
-- calling `advanceTraitList ps ts`, which gives the updated list of
-- traits plus validation messages for the changes that could not be
-- applied.  The lists are assumed to be sorted.
--
-----------------------------------------------------------------------------
module ArM.Types.Advancement.TraitAdvance (
          advanceTraitList
         , processChar
       ) where

import ArM.GameRules
import ArM.Story
import ArM.Trait
import ArM.Types.Advancement.ProtoTrait
import ArM.Types.Advancement.Validation

import Data.List
import Data.Maybe

import ArM.Debug.Trace

-- |
-- = Advancement

-- | Advance a trait using the changes defined by a ProtoTrait.
-- This is the generic entry point, dispatching to the advancement
-- rule for the kind of trait wrapped in the `Trait` type.  A rule
-- that cannot be applied returns a validation message instead.
--
-- Traits are held individually by each character, so a change
-- applies to the trait of the character being advanced only, never
-- to the same-named trait of another character.  The free text of
-- the change follows the merge policy of the 'StoryObject' class
-- where the trait carries its own;  see 'addNarratives'.
advanceTrait :: ProtoTrait -> Trait -> ( Trait, [ Validation ] )
advanceTrait a (PossessionTrait x) = ( PossessionTrait x', vs )
   where (x', vs) = advancePossession a x
advanceTrait a (CharacteristicTrait x) = ( toTrait $ advanceCharacteristic a x, [] )
advanceTrait a (AbilityTrait x) = ( toTrait $ advanceAbility a x, [] )
advanceTrait a (ArtTrait x) = ( toTrait $ advanceArt a x, [] )
advanceTrait a (SpellTrait x) = ( toTrait $ advanceSpell a x, [] )
advanceTrait a (ReputationTrait x) = ( toTrait $ advanceReputation a x, [] )
advanceTrait a (VFTrait x) = ( toTrait $ advanceVF a x, [] )
advanceTrait a (PTraitTrait x) = ( toTrait $ advancePTrait a x, [] )
advanceTrait a (OtherTraitTrait x) = ( toTrait $ advanceOtherTrait a x, [] )
advanceTrait a (ConfidenceTrait x) = ( toTrait $ advanceConfidence a x, [] )
advanceTrait a (EstateTrait x) = ( toTrait $ advanceLab a x, [] )
advanceTrait a (CombatOptionTrait x) = ( CombatOptionTrait x', vs )
   where (x', vs) = advanceCombatOption a x
advanceTrait a (AgeTrait x)
   | Just ag <- aging a = ( AgeTrait $ advanceAge ag x, [] )
   | otherwise = ( AgeTrait x
                 , [ ValidationError "Advancing age with no aging object given" ] )

-- | Apply a list of ProtoTrait advancements to a list of Traits.
--
-- advance a list of traits.  This is the main function used by other
-- modules when characters are advanced.  The result is the updated
-- list of traits, and validation messages for the changes that could
-- not be applied.
advanceTraitList :: [ ProtoTrait ] -> [ Trait ] -> ( [ Trait ], [ Validation ] )
advanceTraitList xs ys = ( filter (not . isNone) ts, vs )
    where (ts, vs) = advanceTraitList' xs ys

-- This is a helper for `advanceTraitList`.  It advances the list
-- of traits, but leaving traits with zero count in.
advanceTraitList' :: [ ProtoTrait ] -> [ Trait ] -> ( [ Trait ], [ Validation ] )
advanceTraitList' [] ys = ( ys, [] )
advanceTraitList' (x:xs) [] = advanceTraitList xs [toTrait x]
advanceTraitList' (x:xs) (y:ys) 
    | x <: y = advanceTraitList xs (toTrait x:y:ys)
    | y <: x = let (ts, vs) = advanceTraitList (x:xs) ys in ( y:ts, vs )
    | otherwise = let (t, vs1)  = advanceTrait x y
                      (ts, vs2) = advanceTraitList xs ( t:ys )
                  in  ( ts, vs1 ++ vs2 )

-- |
-- = Advancement rules for each kind of trait

advanceCharacteristic :: ProtoTrait -> Characteristic -> Characteristic
advanceCharacteristic a =  agingChar apts . newCharScore newscore . ncb (charBonuses a) 
   where newscore = score a
         apts = agingPts a
         ncb b x = x { charBonusList = b ++ charBonusList x }

-- | Add aging points to a characteristic and reduce it if necessary
agingChar  :: Maybe Int -> Characteristic -> Characteristic
agingChar  Nothing x = x
agingChar  (Just pt) x 
      | newpoints > asc = x { charScore = sc-1, agingPoints = 0 }
      | otherwise = x { agingPoints = newpoints }
    where newpoints = pt + agingPoints x
          sc = charScore x
          asc = abs sc

-- | Change the score of a characteristic.
-- This applies typically as a result of CrMe/CrCo rituals.
newCharScore  :: Maybe Int -> Characteristic -> Characteristic
newCharScore  Nothing x = x
newCharScore  (Just s) x = x { charScore = s }

-- | Advance a virtue or flaw.  The free text of the change is
-- ignored:  abilities and virtues are generic kinds of traits,
-- held individually by each character, and the text given when the
-- trait was created stays as it is.
advanceVF :: ProtoTrait -> VF -> VF
advanceVF a x = x { vfMultiplicity = vfMultiplicity x + (fromMaybe 1 $ multiplicity a) }
-- | Advance an ability.  The free text of the change is ignored,
-- like for virtues and flaws;  see 'advanceVF'.
advanceAbility :: ProtoTrait -> Ability -> Ability
advanceAbility a x = 
      updateBonus (bonusScore a) $ um (multiplyXP a) $
      updateAbilitySpec (spec a) $ updateAbilityXP lim y x
  where y = calcXP m (abilityExcessXP x) (xp a) + fromMaybe 0 (bonusXP a)
        m = abilityMultiplier x
        um Nothing ab = ab 
        um abm ab = ab { abilityMultiplier = fromMaybe 1.0 abm }
        lim = levelCap a
advanceArt :: ProtoTrait -> Art -> Art
advanceArt a x = 
      updateArtBonus (bonusScore a) $ um (multiplyXP a) $ 
      updateArtXP lim y x 
  where y = calcXP m (artExcessXP x) (xp a) + fromMaybe 0 (bonusXP a)
        m = artMultiplier x
        um Nothing ab = ab 
        um abm ar = ar { artMultiplier = fromMaybe 1.0 abm }
        lim = levelCap a
advanceSpell :: ProtoTrait -> Spell -> Spell
advanceSpell a x = updateSpellXP y           -- add XP and update score
                 $ updateSpellMastery ms     -- add new mastery options
                 $ um (multiplyXP a)         -- update multiplier 
                 $ addText
                 $ f (spellRecord a) x
  where y = calcXP m (spellExcessXP x) (xp a) + fromMaybe 0 (bonusXP a)
        m = spellMultiplier x
        ms = fromMaybe [] $ mastery a
        um Nothing ab = ab 
        um abm ar = ar { spellMultiplier = fromMaybe 1.0 abm }
        -- the spell record from the central database is replaced
        -- wholesale, never merged:  the free text of the change
        -- goes to the character's own text on the spell trait
        f Nothing xx = xx
        f (Just r) xx = xx { spellTRecord = Just r }
        addText = addNarratives (narrative a) . addComments (comment a)
advanceReputation :: ProtoTrait -> Reputation -> Reputation
advanceReputation a x = updateRepXP y x
  where y = (repExcessXP x) + (fromMaybe 0 $ xp a)
advancePTrait :: ProtoTrait -> PTrait -> PTrait
advancePTrait _ x = trace "Warning! Advancement not implemented for personality traits"  x
advanceConfidence :: ProtoTrait -> Confidence -> Confidence
advanceConfidence a = updateCScore (score a) . updateCPoints (points a) 
   where updateCScore Nothing x = x
         updateCScore (Just y) x = x { cscore = y }
         updateCPoints Nothing x = x
         updateCPoints (Just y) x = x { cpoints = y + cpoints x }

advanceOtherTrait :: ProtoTrait -> OtherTrait -> OtherTrait
advanceOtherTrait a x = updateOther y x
  where y = otherExcess x + (fromMaybe 0 $ points a)

advancePossession :: ProtoTrait -> Possession -> ( Possession, [ Validation ] )
advancePossession p x = f (possession p)
    where f Nothing = ( x, [ ValidationError "Advancing possession with no possession given" ] )
          -- a negative count takes items away, and the trait is lost
          -- when the last one goes;  this is used for possessions
          -- given away to another character or covenant
          f (Just i) | count i < 0 =
                 ( x { itemCount = max 0 (itemCount x + count i) }, [] )
          f (Just i)
             | uniqueItem x = ( advanceItem i x, [] )
             | uniqueItem i && count x > 1 =
                 ( x, [ ValidationError "Cannot make a non-unique item unique" ] )
             | otherwise = ( addCount x ( count i ), [] )
-- | Advance a possession.  The description and comment of the new
-- item are added before the text the old item has, through the
-- standard 'addNarratives' and 'addComments' of the 'StoryObject'
-- class;  every other field replaces the old or accumulates as
-- noted in the record update.
advanceItem :: Possession -> Possession -> Possession
advanceItem new old = addNarratives (narrative new) $ addComments (comment new) $ old
     { bookTexts = bookTexts new ++ bookTexts old
     , qualityBonus = qualityBonus new
     , labTexts = labTexts new ++ labTexts old
     , weaponStats = weaponStats new ++ weaponStats old
     , weapon = weapon new ++ weapon old
     , armourStats = armourStats new ++ armourStats old
     , armour = armour new ++ armour old
     , enchantment = advanceEnchantment (enchantment new) (enchantment old)
     , itemArt = itemArt new
     , pawns = pawns old + pawns new
     , visTime = visTime new
     , visYield = visYield old + visYield new
     , acTo = acTo new
     , silver = silver old + silver new
     , silverYield = silverYield old + silverYield new
     , staff = staff new
     , itemDate = itemDate new
     }

-- | Advance a lab.  The new lab replaces the old one, name and
-- state alike, except that the free text is carried over:  the
-- description and comment of the change are added before the text
-- the lab already has, as 'advanceItem' does for possessions.
advanceLab :: ProtoTrait -> Lab -> Lab
advanceLab p x = maybe x f (lab p)
   where f l = addNarratives (narrative l) $ addComments (comment l) x

advanceCombatOption :: ProtoTrait -> CombatOption -> (CombatOption, [ Validation ])
advanceCombatOption p x = maybe ( x, [ ValidationError "Advancing combat option with no option given" ] )
                               ( \ c -> (c, []) ) (combat p)

-- |
-- = Auxiliary update functions

-- | Change the speciality of an Ability
updateAbilitySpec :: Maybe String -> Ability -> Ability
updateAbilitySpec Nothing a = a
updateAbilitySpec (Just x) a = a { speciality = Just x }

-- | Add XP to an Ability and update the score if required.
updateAbilityXP :: Maybe Int -> XPType -> Ability -> Ability
updateAbilityXP lim x ab
    | Just l <- lim, l <= abilityScore ab = ab
    | x < tr = ab { abilityExcessXP = x }
    | otherwise = updateAbilityXP lim (x-tr) 
                $ ab { abilityScore = sc+1, abilityExcessXP = 0 }
    where sc = abilityScore ab
          tr = fromIntegral (sc+1)*5

-- | Add XP to a reputation and update the score if required.
updateRepXP :: XPType -> Reputation -> Reputation
updateRepXP x ab | x < tr = ab { repExcessXP = x }
                 | otherwise = updateRepXP (x-tr) $ ab { repScore = sc+1 }
    where sc = repScore ab
          tr = fromIntegral $ (sc+1)*5

-- | Add XP to an art and update the score if required.
updateArtXP :: Maybe Int ->  XPType -> Art -> Art
updateArtXP lim x ab
    | Just l <- lim, l <= artScore ab = ab
    | x < tr = ab { artExcessXP = x }
    | otherwise = updateArtXP lim (x-tr) $ ab { artScore = sc+1, artExcessXP = 0 }
   where sc = artScore ab
         tr = fromIntegral (sc+1)


updateSpellXP :: XPType -> Spell -> Spell
updateSpellXP x ab | x < tr = ab { spellExcessXP = x }
                   | otherwise = updateSpellXP (x-tr) $ ab { masteryScore = sc+1 }
    where sc = masteryScore ab
          tr = fromIntegral $ (sc+1)*5
updateSpellMastery :: [String] -> Spell -> Spell
updateSpellMastery ms t = t { masteryOptions = (masteryOptions t) ++ ms }


updateBonus :: Maybe Int -> Ability -> Ability
updateBonus Nothing a = a 
updateBonus (Just x) a = a { abilityBonus = x + abilityBonus a }

updateArtBonus :: Maybe Int -> Art -> Art
updateArtBonus Nothing a = a 
updateArtBonus (Just x) a = a { artBonus = x + artBonus a }

-- |
-- = Postprocessing of traits

-- | Process bonuses to characteristics, typically granted by virtues.
-- THis has to be applied after validation of the points expenditure at
-- char gen.
processChar :: Trait -> Trait 
processChar (CharacteristicTrait c) = CharacteristicTrait $ processChar' c
processChar c = c


processChar' :: Characteristic -> Characteristic 
processChar' c = c { charScore = sc, charBonusList = xs }
   where (sc,xs) = processChar'' (charScore c, sortOn (abs . fst) $ charBonusList c)

processChar'' :: (Int,[(Int,Int)]) -> (Int,[(Int,Int)]) 
processChar'' (x,[]) = (x,[])
processChar'' (y,x:xs) = (sc,x:xs)
          where sc | fst x < 0 = max (y + snd x) (fst x)
                   | otherwise = min (y + snd x) (fst x)
