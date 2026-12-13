-- The HOutput instances in this module are deliberate orphans: the
-- class lives in ArM.Markdown.Output and the types in ArM.Types.*, and
-- this module is where the rendering of this domain belongs.
{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.Traits
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  'HOutput' instances and helpers for traits and
--                possessions.
--
-- This module holds the rendering of the simple trait types, as well
-- as the shared helpers 'traitH', 'listVFH', and 'listPossessionsH'
-- used by the character and covenant sheets.
--
-----------------------------------------------------------------------------
module ArM.Markdown.Traits (
          traitH
         , listVFH
         , listPossessionsH
       ) where

import Data.HList
import Data.KeyPair
import ArM.Markdown.Output
import ArM.Markdown.HList
import ArM.Markdown.Possession
import ArM.Markdown.Spell
import ArM.Markdown.VF
import ArM.Trait
import ArM.Types.Advancement
import ArM.Story
import ArM.Helper

-- | Make a list of virtues and flaws
listVFH :: [ VF ] -> HList
listVFH = HList "### Virtues and Flaws" . map indentList . map vfH

-- | Render a StoryObject
traitH :: (Show t, StoryObject t) => t -> HList
traitH ob = HList (show ob) hs
   where hs = filterNothing [ narrativeH ob , commentH ob ]

-- | Make a list of possessions in Markdown.  Books owned by the
-- character are listed; the covenant library has its own page.
listPossessionsH :: [ Possession ] -> HList
listPossessionsH ps = HList "### Possessions"
      [ HList "#### Mundane Equipment"
      $ f [ printPossessionsH "Silver"
               (filter ( (/=0) . silver ) ps
               ++  filter ( (/=0) . silverYield ) ps)
           , printPossessionsH "Weapons" $ filter isWeapon ps
           , printPossessionsH "Armour" $ filter isArmour ps
           , printPossessionsH "Equipment" $ filter isMundaneEquipment ps
           ]
      , ff $ printPossessionsH "Magic Items" $ filter isMagic ps
      , HList "#### Magic Gadgets"
      $ f [ printPossessionsH "Vis" $ filter isVis ps
          , printPossessionsH "Vis sources" $ filter isVisSrc ps
          , printPossessionsH "Arcane Connections" $ filter isAC ps
          ]
      ]
   where f = map indentList . filterNothing
         ff Nothing = hlist ""
         ff (Just (HList s xs)) = HList ("#### "++s) (map indentList xs)

instance HOutput Enchantment  where
   printH = printEnchantedH
instance HOutput Possession  where
   printH = Just . printPossessionH
instance HOutput LabText where
   printH = Just . textH
instance HOutput Book where
    printH = Just . printBookH
instance HOutput SpellRecord where
   printH = Just . spellH
instance HOutput MagicEffect where
   printH = Just . effectH
instance HOutput ProtoTrait where
   printH = jhlist . show
instance HOutput Trait where
   printH (AgeTrait x) = printH  x
   printH x = jhlist $ show x

instance HOutput Age where
   printH c = Just $ HList h $ filterNothing [ lrh, commentH c ]
      where y = ageYears c
            lrs = longevityRitual c
            lrh | lrs < 0 = Nothing
                | otherwise = Just $ hlist $ " Longevity Ritual: " ++ show lrs
            h = bullet ("**Age:** " ++ show y ++ " years (apparent age "
                ++ show (y - apparentYounger c)  ++ ")" )

instance HOutput Lab where
   printH lb = Just $ indentList $ HList ( name lb ) $ filterNothing
         [ jhlist $ "Refinement: " ++ showSigned (labRefinement $ labState lb)
         , jhlist $ "Size: " ++ showSigned (labSize $ labState lb)
         , jhlist $ "Used size: " ++ used ++ " out of " ++ lim
         , jhlist $ "Safety: " ++ saf ++ " (" ++ bas ++ sfl ++ ")"
         , jhlist $ "Aura: " ++ show (labAura $ labState lb)
         , jhlist $ "Traits: " ++ commaList ts
         , jhlist $ "Art Specialisations: " ++ commaList arsp
         , jhlist $ "Activity Specialisations: " ++ commaList acsp
         , narrativeH lb
         , commentH lb
         , Just $ HList "Virtues and Flaws"
                $ filterNothing $ map printH $ labVirtues $ labState lb
         ]
       where ts = filter ( (=="") . labSpecialisation ) tb
             arsp = filter ( (=="Art") . labTrait ) tb
             acsp = filter ( (=="Activity") . labTrait ) tb
             tb = totalBonus lb
             used = showSigned $ usedSize lb
             lim = showSigned $ labVirtueLimit lb
             saf = showSigned $ labSafety lb
             bas = showSigned $ baseSafety lb
             sfl = showSigned $ safety lb

instance HOutput LabVirtue where
   printH v = Just $ HList (name v) $ filterNothing
                   [ narrativeH v
                   , commentH v
                   , jhlist ts
                   ]
        where ts = "Bonuses: " ++ commaList (labVirtueBonus v)

instance HOutput LabBonus where
   printH (LabBonus x "" z) = jhlist $ x ++ " " ++ showBonus z
   printH (LabBonus _ y z) = jhlist $ y ++ " " ++ showBonus z


instance HOutput Confidence where
   printH c = jhlist $
             bullet ("**" ++ cname c ++ "**: " ++ show (cscore c) ++ " ("
             ++ show (cpoints c) ++ ")")
instance HOutput OtherTrait where
   printH c = jhlist $
             bullet ("**" ++ trait c ++ "**: " ++ show (otherScore c) ++ " ("
             ++ show (otherExcess c) ++ ")")

-- * Keypair

instance HOutput FieldValue where
   printH = jhlist . show
instance HOutput KeyPair where
   printH (KeyPair x y) = Just $ HList x [ hlist $ ':':' ':show y, hlist "" ]
instance HOutput KeyPairList where
   printH (KeyPairList xs) = Just $ HList "" $ filterNothing $ map printH xs
