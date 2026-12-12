-- The HOutput instances in this module are deliberate orphans: the
-- class lives in ArM.Markdown.Output and the types in ArM.Types.*, and
-- this module is where the rendering of this domain belongs.
{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.Character
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  'HOutput' instances and helpers for characters.
--
-- This module renders characters and character concepts, including
-- the character sheet, combat stats, and hermetic traits.  The
-- advancement log is rendered by "ArM.Markdown.Advancements".
--
-- The non-monadic 'printH' for 'Character' lacks magus traits.  We
-- have simply not prioritised making a sheet that works without
-- monadic access to the 'Saga'; the monadic 'printS' should be used
-- whenever possible.
--
-----------------------------------------------------------------------------
module ArM.Markdown.Character () where

import Data.HList
import ArM.DB
import ArM.Markdown.Output
import ArM.Markdown.HList
import ArM.Markdown.Advancements
import ArM.Markdown.Traits
import ArM.Markdown.Magus
import ArM.Markdown.Spell
import ArM.Character
import ArM.Trait
import ArM.Types.Harm
import ArM.Story
import ArM.Helper
import Control.Monad
import Control.Monad.State.Lazy
import Data.List ( intercalate )
import Data.Maybe
import ArM.Debug.Trace

instance HOutput Character where
   printH  c = Just $ HList "" $ filterNothing
            [ printH $ concept  c
            , Just $ sheetH c
            , sheetAdv c
            , Just $ advancementH c
            ]
   printS c = get >>= return . characterH c

characterH :: Character -> Saga -> Maybe HList
characterH c saga = Just $ HList "" $ filterNothing
            [ printH $ concept c
            , Just $ sheetSheetH c
            , Just $ combatSheetH c saga
            , magusSheetH c saga
            , sheetAdv c
            ]
sheetAdv :: Character -> Maybe HList
sheetAdv c | isGameStart c = trace ("[sheetAdv] designH "++name c) $ designH c
      | otherwise = Just $  advancementH c

-- | Render a list of objects as a comma-separated list on a single
-- line/paragraph.  This works for any instance of 'Show'.
-- A trailing separator is kept, faithful to the original output.
showlistH :: Show a => String -> [a] -> Maybe HList
showlistH _ [] = Nothing
showlistH s xs = jhlist $ s ++ intercalate ", " (map show xs) ++ ", "

printAgeH :: Character -> HList
printAgeH c | isNothing ag' = hlist "**Age** undefined"
         | otherwise = hlist $ bullet ("**Age:** " ++ show yr ++ " years (apparent age "
            ++ show (yr - apparentYounger ag)  ++ ") Aging Bonus: " ++ showSigned b
            ++ " (" ++ (intercalate ", " $ map f bs) ++ ")")
   where ag' = ageObject c
         ag = fromJust ag'
         yr = ageYears ag
         f (x,y) = x ++ " " ++ showSigned y
         bs = charAgingBonusList c
         b = charAgingBonus c

briefTraitsH :: Character -> Maybe HList
briefTraitsH c = Just $ HList "" $ filterNothing
          [ Just $ printAgeH c
          , Just $ HList "" $ filterNothing $ map printH $ confList c
          , Just $ HList "" $ filterNothing $ map printH $ otherList c
          , showlistH (bullet "**Characteristics:** ")  $ sortTraits $ charList c
          , showlistH (bullet "**Personality Traits:** ")  $ sortTraits $ ptList c
          , showlistH (bullet "**Reputations:** ")  $ sortTraits $ reputationList c
          , showlistH (bullet "**Virtues and Flaws:** ")  $ sortTraits $ vfList c
          ]

sheetH :: Character -> HList
sheetH c = HList "" $ filterNothing
               [ briefTraitsH c
               , showlistH (bullet "**Virtues and Flaws:** ")  $ sortTraits $ vfList c
               , showlistH (bullet "**Abilities:** ")  $ sortTraits $ abilityList c
               , showlistH (bullet "**Arts:** ")  $ sortTraits $ artList c
               , showlistH (bullet "**Spells:** ")  $ sortTraits $ spellList c
               , showlistH (bullet "**Possessions:** ")  $ sortTraits $ characterPossessions c
               , jhlist ""
               , jhlist $ bullet ("Ceremonial Casting Bonus: " ++ showSigned (ceremonialCastingBonus c))
               , jhlist "## Laboratory"
               , jhlist ""
               , jhlist "*Lab totals include aura, general quality, and lab art specialisations, but no activity bonuses, apprentices, or familiars.*"
               ]


-- | Set a list of spells.
-- Each spell is set using 'spellDescH', and the result is indented as a
-- hierarchical list.
sheetSheetH :: Character -> HList
sheetSheetH c = HList ( "## Character Sheet " ++ (show $ gameSeason c) )
               $ filterNothing
               [ briefTraitsH c
               , Just $ indentList $ HList "**Abilities:**"
                        (map traitH ( sortTraits $ abilityList c ))
               , Just $ listVFH $ vfList c
               , Just $ listPossessionsH $ characterPossessions c
               , jhlist ""
               ]
combatSheetH  :: Character -> Saga -> HList
combatSheetH  c saga = printCombatH saga c

instance HOutput CharacterConcept where
   printH = conceptPrintH "/images/"
   printS cov = get >>= return . fromMaybe "/images/" . imagePath
                    >>= ( \ x -> return ( conceptPrintH x cov ) )

conceptPrintH :: String -> CharacterConcept -> Maybe HList
conceptPrintH dir c = Just $ HList ("# " ++ nm )
               [ img
               , hlist ""
               , dlMaybeH (show (charType c)) ( briefConcept c )
               , dlMaybeH "Quirk" (  quirk c )
               , dlMaybeH "Appearance" (  appearance c )
               , dlMaybeH "Born" ( fmap show $ born c )
               , dlMaybeH "Player" ( player c )
               , fromMaybe (hlist "") ( printH $ charGlance c )
               , fromMaybe (hlist "") ( printH $ charData c )
               ]
          where img | isNothing (portrait c) = hlist ""
                    | otherwise = hlist imgfn
                imgfn = ("![" ++ nm ++ "](" ++ dir ++ fromJust (portrait c) ++ ")")
                nm = fullConceptName c

-- ** Combat

-- | Set the Combat Stats of the Character as an 'HList'
printCombatH :: Saga -> Character -> HList
printCombatH saga cs = HList "## Combat" (map hlist $ combatTable tab)
    where tab = computeCombatStats ( weaponsDB saga ) cs

combatTable :: [CombatLine] -> [String]
combatTable xs = combatHead1:combatHead2:combatBody0 xs

-- | Set the table body for 'printCombatMD'
combatBody0 :: [CombatLine] -> [String]
combatBody0 = map combatLine

-- | Set a single line for 'printCombatMD'
combatLine :: CombatLine -> String
combatLine c = "| " ++ intercalate " | " cells ++ " |"
    where cells = [ combatLabel c
                  , show $ combatInit c
                  , showstat $ combatAtk c
                  , showstat $ combatDef c
                  , showstat $ combatDam c
                  , showstat $ combatRange c
                  , show $ combatLoad c
                  , combatComment c
                  ]

-- | Set the header for 'printCombatMD'
combatHead1 :: String
combatHead1 = "| Weapon | Init | Atk | Def | Dam | Range | Load | Comment |"
combatHead2 :: String
combatHead2 = "|  :- |  -: |  -: |  -: |  -: |  -: |  -: | :- |"

-- ** Magus traits

magusSheetH :: Character -> Saga -> Maybe HList
magusSheetH c saga
   | isMagus c = Just $ HList "## Hermetic traits"
               [ artVisH c
               , hlist ""
               , printFullGrimoireH (spells saga)
                  $ sortTraits $ spellsWithScores (spells saga) c
               , hlist ""
               , HList "" $ map hlist $ printCastingTotals c
               , hlist ""
               , hlist $ bullet ("Ceremonial Casting Bonus: "
                       ++ showSigned (ceremonialCastingBonus c))
               , hlist ""
               , hlist "## Laboratory"
               , hlist ""
               , HList "" $ map hlist $ printLabTotals c
               , hlist ""
               , fromMaybe (hlist "") $ printH $ characterLab c
               ]
   | otherwise = Nothing

-- | Set a list of spells.
printFullGrimoireH :: SpellDB -> [Spell] -> HList
printFullGrimoireH db xs = HList "## Spells"
                         [ hlist ""
                         , HList "" $ map (indentList . spellDescH) ys
                         , hlist ""
                         , hlist $ "Total: " ++show (totalLevels xs)
                            ++ " levels of spells."
                         ]
   where ys = [ (x,f x) | x <- xs ]
         f x = spellTRecord x `mplus` spellLookup (traitKey x) db
