{-# LANGUAGE DeriveGeneric #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Character.CharacterSheet
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
--
-- The CharacterSheet type is a façade exposing lists for each kind of trait.
-- The module also includes convenience functions to calculate derived stats
-- such as casting totals.
--
-----------------------------------------------------------------------------
module ArM.Character.CharacterSheet (
          characterType
         , isGrog
         , isMagus
         , ageObject
         , age
         , vfList
         , abilityList
         , artList
         , spellList
         , reputationList
         , ptList
         , charList
         , confList
         , otherList
         , characterPossessions
         , combatList
         , characterLab
         , sheetPossession
         , sheetAbilityScore
         , sheetArtScore
         , sheetCharacteristicScore
         , ceremonialCastingBonus
         , spellsWithScores
         , labTotals
         , castingTotals
         , sheetVis
         , teacherSQcalc
       ) where

import ArM.Types.Advancement
import ArM.Types.Harm
import ArM.Trait
import ArM.DB
import ArM.Helper

import Data.Maybe
import Data.List

-- import ArM.Debug.Trace


vfList :: Character -> [ VF ]
vfList = filterNothing . map getTrait . traits
abilityList :: Character -> [ Ability ]
abilityList = filterNothing . map getTrait . traits
artList :: Character -> [ Art ]
artList = filterNothing . map getTrait . traits
spellList :: Character -> [ Spell ]
spellList = filterNothing . map getTrait . traits
reputationList :: Character -> [ Reputation ]
reputationList = filterNothing . map getTrait . traits
ptList :: Character -> [ PTrait ]
ptList = filterNothing . map getTrait . traits
charList :: Character -> [ Characteristic ]
charList = filterNothing . map getTrait . traits
confList :: Character -> [ Confidence ]
confList  = filterNothing . map getTrait . traits
otherList :: Character -> [ OtherTrait ]
otherList  = filterNothing . map getTrait . traits

characterPossessions :: Character -> [ Possession ]
characterPossessions = filterNothing . map getTrait . traits 

labList :: Character -> [ Lab ]
labList  = filterNothing . map getTrait . traits
combatList :: Character -> [ CombatOption ]
combatList  = filterNothing . map getTrait . traits
-- csTraits :: [ Trait ]
-- csTraits = traits
--

-- | Return the character's lab if any
characterLab :: Character -> Maybe Lab
characterLab = f . labList 
   where f [] = Nothing
         f (lb:_) = Just lb

-- | Get a given `Possession` from the character sheet
sheetPossession :: Character -> TraitKey -> Maybe Possession
sheetPossession cs k = ( findTrait k . characterPossessions ) cs

-- | Get the score and speciality in a given ability.
sheetAbilityScore :: Character -> TraitKey -> (Int,Maybe String)
sheetAbilityScore cs k | Just x <- t = (abilityScore x, speciality x)
                     | otherwise = (0,Nothing)
     where t = ( findTrait k . abilityList ) cs
-- | Get a given art score 
sheetArtScore :: Character -> TraitKey -> Int
sheetArtScore cs k | Just x <- t = artScore x
                 | otherwise = 0
     where t = ( findTrait k . artList ) cs
-- | Get a given characteristic score 
sheetCharacteristicScore :: Character -> TraitKey -> Int
sheetCharacteristicScore cs k | Just x <- t = charScore x
                 | otherwise = 0
     where t = ( findTrait k . charList ) cs


-- | Helper for `castingScore`
castingScore' :: Character -> [TraitKey] -> [TraitKey] -> Int
castingScore' cs ts fs = t + f + sta
    where t = minl $  map (sheetArtScore cs) ts
          f = minl $  map (sheetArtScore cs) fs
          sta = sheetCharacteristicScore cs (CharacteristicKey "Sta")
          minl [] = 0
          minl (x:xs) = foldl min x xs

ritualCastingBonus :: Character -> Int
ritualCastingBonus = ritualCastingBonus' "Ritual Casting"
ceremonialCastingBonus :: Character -> Int
ceremonialCastingBonus = ritualCastingBonus' "Ceremonial Casting"

ritualCastingBonus' :: String -> Character -> Int
ritualCastingBonus' sp cs = p + a
    where (p',ps) = sheetAbilityScore cs (AbilityKey "Philosophiae" ) 
          (a',as) = sheetAbilityScore cs (AbilityKey "Artes Liberales" ) 
          a | fromMaybe "" as == sp = a' + 1
            | otherwise = a' 
          p | fromMaybe "" ps == sp = p' + 1
            | otherwise = p' 

-- | Return the Casting Score for a given spell.
-- The function depends both on the Spell trait from the Character
-- and a generic spell description from a SpellDB.
castingScore :: SpellDB    -- ^ Spell DB with general descriptions of the spells
             -> Character  -- ^ Current character sheet
             -> Spell      -- ^ the spell
             -> Int        -- ^ Computed casting score
castingScore db cs spell = f (findSpellRecord db spell) (findTrait k (traits cs))
   where f Nothing _ = 0
         f _ Nothing = 0
         f (Just rec) (Just sp) = castingScore' cs ts fs + mf (getTrait sp) + rb
            where ts = (ArtKey $ technique rec):(map ArtKey $ techniqueReq rec)
                  fs = (ArtKey $ form rec):(map ArtKey $ formReq rec)
                  rb | isRitual rec = ritualCastingBonus cs
                     | otherwise = 0
         mf Nothing = 0
         mf (Just x) = masteryScore x
         k = traitKey spell

spellsWithScores :: SpellDB -> Character -> [ Spell ]
spellsWithScores db cs = map (addCastingScore db cs) (spellList cs)
addCastingScore :: SpellDB -> Character -> Spell -> Spell
addCastingScore db cs sp =  sp { spellCastingScore = sc }
   where sc = Just $ castingScore db cs sp 

-- | Return the Lab Total a given TeFo combo.
labTotal :: Character -- ^ Current character sheet
             -> TraitKey       -- ^ Key identifying the technique
             -> TraitKey       -- ^ Key identifying the form
             -> Int            -- ^ Computed lab total
labTotal cs te fo = labTotalBase cs te fo + labTotalBonus cs te fo

-- | Return the Lab Bonuses for a given TeFo.
labTotalBonus :: Character -- ^ Current character sheet
             -> TraitKey       -- ^ Key identifying the technique
             -> TraitKey       -- ^ Key identifying the form
             -> Int            -- ^ Computed lab total
labTotalBonus = labTotalBonus' . characterLab

-- | Return the Lab Bonuses for a given TeFo and Lab.
labTotalBonus' :: Maybe Lab -- ^ Current character sheet
             -> TraitKey       -- ^ Key identifying the technique
             -> TraitKey       -- ^ Key identifying the form
             -> Int            -- ^ Computed lab total
labTotalBonus' (Just lb) (ArtKey te) (ArtKey fo) = g + t + f
    where g = labAura (labState lb) + gq lb
          t = getLabArt te lb 
          f = getLabArt fo lb
labTotalBonus' _ _ _ = 0

-- | Return the Lab Total a given TeFo combo without lab bonuses.
labTotalBase :: Character -- ^ Current character sheet
             -> TraitKey       -- ^ Key identifying the technique
             -> TraitKey       -- ^ Key identifying the form
             -> Int            -- ^ Computed lab total
labTotalBase cs te fo = ts + fs + int + mt
   where ts = sheetArtScore cs te
         fs = sheetArtScore cs fo
         int = sheetCharacteristicScore cs (CharacteristicKey "Int" ) 
         (mt,_) = sheetAbilityScore cs (AbilityKey "Magic Theory" ) 

-- | Lab totals for each TeFo combo.
-- This is used to render a table of lab totals on the character sheet.
labTotals :: Character -- ^ Current character sheet
             -> [[Int]]     -- ^ Computed lab totals 
labTotals cs = [ [ labTotal cs te fo | te <- techniques ] | fo <- forms ]

-- | Casting totals for each TeFo combo.
-- This is used to render a table of casting totals on the character sheet.
castingTotals :: Character -- ^ Current character sheet
             -> [[Int]]     -- ^ Computed casting totals 
castingTotals cs = [ [ castingTotal cs te fo | te <- techniques ] | fo <- forms ]

-- | Return the Lab Total a given TeFo combo.
castingTotal :: Character -- ^ Current character sheet
             -> TraitKey       -- ^ Key identifying the technique
             -> TraitKey       -- ^ Key identifying the form
             -> Int            -- ^ Computed lab total
castingTotal cs te fo = ts + fs + sta 
   where ts = sheetArtScore cs te
         fs = sheetArtScore cs fo
         sta = sheetCharacteristicScore cs (CharacteristicKey "Sta" ) 

-- | List of Hermetic Techniques
techniques :: [ TraitKey ]
techniques = [ ArtKey te | te <- [ "Cr", "In", "Mu", "Pe", "Re" ] ]

-- | List of Hermetic Forms
forms :: [ TraitKey ]
forms = [ ArtKey fo | fo <- [ "An", "Aq", "Au", "Co", "He", "Ig", "Im", "Me", "Te", "Vi" ] ]


-- * The character interface

-- | The type (Magus/Companion/Grog) of a character.
characterType :: Character -> CharacterType
characterType = charType . concept

-- | Is the character a grog or not?
isGrog :: Character -> Bool
isGrog c = characterType c == Grog

-- | Is the character a magus or not?
isMagus :: Character -> Bool
isMagus c = characterType c == Magus

-- | The age object of the character, if the character has one.
ageObject :: Character -> Maybe Age
ageObject = mhead . filterNothing . map getTrait . traits

-- | The age of the character in years, or -1 if there is no age object.
age :: Character -> Int
age = fromMaybe (-1) . fmap ageYears . ageObject


-- |
-- = Vis

visList :: Character -> [Possession]
visList = filter (isJust . visArt) . characterPossessions

xVis :: Possession -> (String,Int)
xVis p | Just a <- visArt p = (a,itemCount p)
       | otherwise = ("",0)

addVis :: [(String,Int)] -> [(String,Int)]
addVis [] = []
addVis (("",_):xs) = addVis xs
addVis (x:[]) = [x]
addVis (x:y:xs) | fst x == fst y = addVis $ (fst x, snd x+snd y):xs
                | otherwise = x:(addVis $ y:xs)

-- | The character's vis stock aggregated by art.  Each entry has the
-- art key for merging with the art scores and the art code for
-- display.
sheetVis :: Character -> [(TraitKey,String,Int)]
sheetVis = sortOn (\ (k,_,_) -> k ) . map f . addVis . sort . map xVis . visList
    where f (x,y) = ( ArtKey $ take 2 x, take 2 x, y ) 

-- | 
-- = Derived stats 

-- | The source quality of being taught by this character [ArM]: the
-- Communication and Teaching scores, adjusted by the Good Teacher
-- (+3) and Poor Teacher (-1) virtues.
teacherSQcalc :: Character -> Int
teacherSQcalc c = com + teach + vmod
   where com = sheetCharacteristicScore c (CharacteristicKey "Com")
         (teach,_) = sheetAbilityScore c (AbilityKey "Teaching")
         vmod = sum [ f v | v <- vfList c ]
         f v | vfname v == "Good Teacher" = 3
             | vfname v == "Poor Teacher" = -1
             | otherwise = 0
