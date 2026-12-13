{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.Core
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The basic character trait types.
--
-- This module defines the basic trait types which a character or
-- covenant may have: abilities, characteristics, arts, spells,
-- personality traits, reputations, virtues and flaws, confidence,
-- other traits, and combat options.
--
-- Each type is independent of the generic 'Trait' wrapper defined in
-- "ArM.Trait.Trait", which also defines the 'ArM.Trait.TraitClass'
-- interface used to wrap and filter traits of each kind.
--
-----------------------------------Types.------------------------------------------
module ArM.Trait.Core (
         -- * The Trait Types
         Ability(..)
         , Characteristic(..)
         , Art(..)
         , Spell(..)
         , PTrait(..)
         , Reputation(..)
         , VF(..)
         , Confidence(..)
         , OtherTrait(..)
         , CombatOption(..)
         -- * Convenience Functions
         , spellFoTe
       ) where

import ArM.GameRules
import ArM.Helper
import ArM.Trait.TraitKey
import ArM.Trait.SpellRecord
import ArM.Story

import Data.Aeson
import Data.Aeson.Extra

import GHC.Generics

-- * The Trait Types

-- | An ability with XP and score.
data Ability = Ability { abilityName :: String
                        , speciality :: Maybe String
                        , abilityXP :: XPType
                        , abilityScore :: Int
                        , abilityBonus :: Int
                        , abilityMultiplier :: Float
                        , abilityExcessXP :: XPType
                        , abilityNarrative :: [ String ]
                        , abilityComment :: [ String ]
                        }
            deriving (Ord, Eq, Generic)

instance FromJSON Ability where
    parseJSON = withObject "Ability" $ \v -> Ability
        <$> v .: "ability"
        <*> v .:? "speciality"
        <*> v .:? "totalxp" .!= 0
        <*> v .:? "score" .!= 0
        <*> v .:? "bonus" .!= 0
        <*> v .:? "multiplier" .!= 1
        <*> v .:? "xp" .!= 0
        <*> v `parseCollapsedList` "narrative"
        <*> v `parseCollapsedList` "comment"

instance StoryObject Ability where
   name = abilityName
   setName n x = x { abilityName = n }
   narrative = abilityNarrative
   addNarrative s x = x { abilityNarrative = s:narrative x }
   comment = abilityComment
   addComment s x = x { abilityComment = s:comment x }

-- | A characteristic, with aging points.
data Characteristic = Characteristic { characteristicName :: String
                                      , charScore :: Int
                                      , agingPoints :: Int
                                      , charBonusList :: [(Int,Int)]
                                      }
            deriving (Eq, Generic)
instance FromJSON Characteristic where
    parseJSON = withObject "Characteristic" $ \v -> Characteristic
        <$> v .: "name"
        <*> v .:? "score" .!= 0
        <*> v .:? "aging" .!= 0
        <*> v `parseCollapsedList` "bonus"

instance Ord Characteristic where
     compare x y = compare (CharacteristicKey $ characteristicName x)
                           (CharacteristicKey $ characteristicName y)

-- | A technique or form, with XP and score.
data Art = Art { artName :: String
                , artXP :: XPType
                , artScore :: Int
                , artBonus :: Int
                , artMultiplier :: Float
                , artExcessXP :: XPType
                }
            deriving (Eq, Generic)
instance Ord Art where
     compare x y = compare (ArtKey $ take 2 $ artName x)
                           (ArtKey $ take 2 $ artName y)

-- | A spell known by the character.
data Spell = Spell { spellName :: String
                    , spellTeFo :: String
                    , spellLevel :: Int
                    , spellXP :: XPType
                    , masteryScore :: Int
                    , spellExcessXP :: XPType
                    , spellMultiplier :: Float
                    , masteryOptions :: [String]
                    , spellCastingScore :: Maybe Int
                    , spellNarrative :: [ String ]
                    , spellTComment :: [ String ]
                    , spellTRecord :: Maybe SpellRecord
                    }
            deriving (Ord, Eq, Generic)

-- | Return a string of Form/Technique for sorting
spellFoTe :: Spell -> String
spellFoTe = fote . spellTeFo


-- | Personality trait
data PTrait = PTrait { ptraitName :: String, pscore :: Int }
            deriving (Ord, Eq, Generic)

-- | Reputation object
data Reputation = Reputation { reputationName :: String  -- ^ contents of the reputation
                              , repLocale :: String       -- ^ domain or location of the reputation
                              ,  repXP :: XPType          -- ^ total XP in the reputation (used?)
                              ,  repScore :: Int          -- ^ reputation Score
                              ,  repExcessXP :: XPType    -- ^ XP towards next level in the reputation
                              }
            deriving (Ord, Eq, Generic)

-- | Virtues and flaws.  The same data type is used for both virtues and
-- flaws as well as covenant hooks and boons.
data VF = VF { vfname :: String    -- ^ name of the virtue/flaw
              , vfDetail :: String  -- ^ detail, where the virtue/flaw has options
              , vfcost :: Int       -- ^ cost, should be zero for free/inferred virtues/flaws
              , vfAppliesTo :: Maybe TraitKey  -- ^ not used
              , vfMultiplicity :: Int          -- ^ number of times the virtue/flaw is take
              , vfComment :: [ String ]         -- ^ freeform comment
              , vfNarrative :: [ String ]       -- ^ freeform story narration
              }
            deriving (Ord, Eq, Generic)
instance ToJSON VF where
    toJSON x = objectOmitting $
        [ Just ("name" .= vfname x)
        , pairIf (vfDetail x /= "") "detail" (vfDetail x)
        , pairIf (vfcost x /= 0) "cost" (vfcost x)
        , Just ("appliesTo" .= vfAppliesTo x)
        , pairIf (vfMultiplicity x /= 1) "count" (vfMultiplicity x)
        , pairIf (not (null (vfComment x))) "comment" (vfComment x)
        , pairIf (not (null (vfNarrative x))) "narrative" (vfNarrative x)
        ]
instance FromJSON VF where
    parseJSON = withObject "VF" $ \v -> VF
        <$> v .: "name"
        <*> v .:? "detail" .!= ""
        <*> v .:? "cost"  .!= 0
        <*> v .:? "appliesTo"
        <*> v .:? "count" .!= 1
        <*> v `parseCollapsedList` "comment"
        <*> v `parseCollapsedList` "narrative"

instance Countable VF where
    count = vfMultiplicity
    addCount x n = x { vfMultiplicity = vfMultiplicity x + n }
instance StoryObject VF where
   name ob = vfname ob ++ f (vfDetail ob)
        where f "" = ""
              f x = " [" ++ x ++ "]"
   setName n x = x { vfname = n }
   narrative ob = vfNarrative ob
   addNarrative s x = x { vfNarrative = s:narrative x }
   comment = vfComment
   addComment s x = x { vfComment = s:comment x }

-- | The free text of a spell is the character's own;  the spell
-- record from the central database, by contrast, is never merged.
instance StoryObject Spell where
   name = spellName
   setName n x = x { spellName = n }
   narrative = spellNarrative
   addNarrative s x = x { spellNarrative = s:narrative x }
   comment = spellTComment
   addComment s x = x { spellTComment = s:comment x }


-- | The Confidence trait covers True Faith as well as Confidence,
-- and potentially other traits where points are accumulated without
-- limit and independently of the score.
data Confidence = Confidence { cname :: String, cscore :: Int, cpoints :: Int }
            deriving ( Ord, Eq, Generic)
-- | OtherTrait covers warping and decrepitude, and potentially other singular
-- traits which progress like abilities.
data OtherTrait = OtherTrait { trait :: String
                              , otherScore :: Int
                              , otherExcess :: Int
                              }
            deriving (Ord, Eq, Generic)


-- * Show instances

instance Show VF  where
   show a = vfname a ++ f sp ++ " (" ++ cst ++ ")"
      where sp = vfDetail a
            f "" = ""
            f x = " [" ++ x ++ "]"
            cst | m == 1 = show (vfcost a)
                | otherwise = show (vfcost a) ++ "x" ++ show m
            m = vfMultiplicity a
instance Show Confidence  where
   show a = cname a ++ ": " ++ show (cscore a) ++ " (" ++ show (cpoints a) ++ ")"
instance Show OtherTrait  where
   show a = trait a ++ ": " ++ show (otherScore a) ++ " (" ++ show (otherExcess a) ++ ")"
instance Show PTrait  where
   show a = ptraitName a ++ " " ++ show (pscore a)
instance Show Ability  where
   show a = abilityName a ++ " [" ++ showspec sp ++ "] "
           ++ show (abilityScore a)
           ++ showBonus (abilityBonus a)
           ++ " (" ++ showNum (abilityExcessXP a) ++ "xp)"
           ++ f (abilityMultiplier a)
       where showspec Nothing = "  --  "
             showspec (Just s) = s
             sp = speciality a
             f 1 = ""
             f x = " [xp x" ++ show x ++  "]"
instance Show Characteristic  where
   show a = characteristicName a ++ " " ++ showSigned (charScore a)
           ++ showA (agingPoints a)
        where showA x | x == 0 = ""
                     | otherwise = " (" ++ show x ++ " aging points)"
instance Show Spell  where
   show a = "*" ++ spellName a ++ "* "
            ++ spellTeFo a ++ show (spellLevel a) ++ f (spellCastingScore a)
       where f Nothing = ""
             f (Just x) = " (" ++ show x ++ ")"
instance Show Art  where
   show a = artName a ++ " "
           ++ show (artScore a)
           ++ showBonus (artBonus a)
           ++ " (" ++ showNum (artExcessXP a) ++ "xp) "
           ++ f (artMultiplier a)
       where f 1 = ""
             f x = " [xp x" ++ show x ++  "]"
instance Show Reputation where
   show a = reputationName a ++ " [" ++ (repLocale a) ++ "] "
           ++ show (repScore a) ++ " (" ++ showNum (repExcessXP a) ++ ") "

-- * Combat Options

-- | A CombatOption is a combination of weapons for which to list combat stats.
--
-- It needs to link with a `Weapon` (and optionally a shield) which may be
-- generic or unique.  If the weapon can be used in different modes, the
-- ability has to be linked as well.
data CombatOption = CombatOption
     { combatName :: String          -- ^ Describing Name of the weapon combination
     , combatWeapon :: String        -- ^ The main weapon
     , combatShield :: Maybe String  -- ^ A Shield is optional
     , combatAbility :: Maybe String
     }  deriving (Eq,Ord,Generic)

instance Show CombatOption where
   show co = "Combat Option: " ++ combatName co ++ ab ++ " " ++ (combatWeapon co) ++ sh
      where ab | Just v <- combatAbility co = " (" ++ v ++ ")"
                | otherwise = ""
            sh | Just v <- combatShield co = "/" ++ v
               | otherwise = ""

instance ToJSON CombatOption where
    toJSON x = objectOmitting $
        [ pairIf (combatName x /= "") "name" (combatName x)
        , Just ("weapon" .= combatWeapon x)
        , Just ("shield" .= combatShield x)
        , Just ("ability" .= combatAbility x)
        ]
instance FromJSON CombatOption where
    parseJSON = fmap f . parseJSON'
      where f p | combatName p == "" = p { combatName = combatWeapon p }
                | otherwise = p
            parseJSON' = withObject "CombatOption" $ \v -> CombatOption
                    <$> v .:?  "name" .!= ""
                    <*> v .:   "weapon"
                    <*> v .:?  "shield"
                    <*> v .:?  "ability"

-- * JSON instances

instance FromJSON Art
instance FromJSON Spell where
    parseJSON = withObject "Spell" $ \v -> Spell
        <$> v .:? "spellName" .!= ""
        <*> v .:? "spellTeFo" .!= ""
        <*> v .:? "spellLevel" .!= 0
        <*> v .:? "spellXP" .!= 0
        <*> v .:? "masteryScore" .!= 0
        <*> v .:? "spellExcessXP" .!= 0
        <*> v .:? "spellMultiplier" .!= 1
        <*> v .:? "masteryOptions" .!= []
        <*> v .:? "spellCastingScore"
        <*> v `parseCollapsedList` "narrative"
        <*> v `parseCollapsedList` "comment"
        <*> v .:? "spellTRecord"
instance FromJSON PTrait
instance FromJSON Reputation
instance FromJSON Confidence
instance FromJSON OtherTrait
instance ToJSON Ability where
    toJSON x = objectOmitting $
        [ Just ("ability" .= abilityName x)
        , Just ("speciality" .= speciality x)
        , pairIf (abilityXP x /= 0) "totalxp" (abilityXP x)
        , pairIf (abilityScore x /= 0) "score" (abilityScore x)
        , pairIf (abilityBonus x /= 0) "bonus" (abilityBonus x)
        , pairIf (abilityMultiplier x /= 1) "multiplier" (abilityMultiplier x)
        , pairIf (abilityExcessXP x /= 0) "xp" (abilityExcessXP x)
        , pairIf (not (null (abilityNarrative x))) "narrative" (abilityNarrative x)
        , pairIf (not (null (abilityComment x))) "comment" (abilityComment x)
        ]
instance ToJSON Characteristic
instance ToJSON Art
instance ToJSON Spell where
    toJSON x = objectOmitting $
        [ Just ("spellName" .= spellName x)
        , Just ("spellTeFo" .= spellTeFo x)
        , pairIf (spellLevel x /= 0) "spellLevel" (spellLevel x)
        , pairIf (spellXP x /= 0) "spellXP" (spellXP x)
        , pairIf (masteryScore x /= 0) "masteryScore" (masteryScore x)
        , pairIf (spellExcessXP x /= 0) "spellExcessXP" (spellExcessXP x)
        , pairIf (spellMultiplier x /= 1) "spellMultiplier" (spellMultiplier x)
        , pairIf (not (null (masteryOptions x))) "masteryOptions" (masteryOptions x)
        , Just ("spellCastingScore" .= spellCastingScore x)
        , pairIf (not (null (spellNarrative x))) "narrative" (spellNarrative x)
        , pairIf (not (null (spellTComment x))) "comment" (spellTComment x)
        , Just ("spellTRecord" .= spellTRecord x)
        ]
instance ToJSON PTrait
instance ToJSON Reputation
instance ToJSON Confidence
instance ToJSON OtherTrait
