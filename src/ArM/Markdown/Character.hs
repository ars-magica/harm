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
-- A full character sheet needs monadic access to the 'Saga' to look
-- up spell and weapon details, so rendering goes through 'printS';
-- the non-monadic 'printH' renders only the concept and the
-- advancement log.
--
-----------------------------------------------------------------------------
module ArM.Markdown.Character () where

import Data.HList
import ArM.DB
import ArM.Markdown.Output
import ArM.Markdown.HList
import ArM.Markdown.Advancements
import ArM.Markdown.Traits
import ArM.Markdown.Possession ( printPossessionsH )
import ArM.Markdown.Magus
import ArM.Markdown.Spell
import ArM.Character
import ArM.Trait
import ArM.Types.Harm
import ArM.Story
import ArM.Helper
import Control.Monad.State.Lazy
import Data.List ( intercalate )
import Data.Maybe
import ArM.Debug.Trace

instance HOutput Character where
   -- The non-monadic printH is a fallback: a full character sheet
   -- needs monadic access to the Saga, so printH renders only the
   -- parts that do not depend on it.  See printS.
   printH  c = Just $ HList "" $ filterNothing
            [ printH $ concept  c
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
showlistH :: Show a => String -> [a] -> Maybe HList
showlistH _ [] = Nothing
showlistH s xs = jhlist $ s ++ commaList xs

printAgeH :: Character -> HList
printAgeH c = maybe (hlist "**Age** undefined") g (ageObject c)
   where g ag = indentList $ HList ageline $ commentH ag
          where yr = ageYears ag
                ageline = "**Age:** " ++ show yr ++ " years (apparent age "
                          ++ show (yr - apparentYounger ag)  ++ ") Aging Bonus: "
                          ++ showSigned b ++ " (" ++ (intercalate ", " $ map f bs) ++ ")"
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

-- | Set a list of spells.
-- Each spell is set using 'spellDescH', and the result is indented as a
-- hierarchical list.
sheetSheetH :: Character -> HList
sheetSheetH c = HList ( "## Character Sheet " ++ (show $ gameSeason c) )
               $ filterNothing
               [ briefTraitsH c
               , Just $ indentList $ HList "**Abilities:**"
                        (map ( storyObjectH show ) ( sortTraits $ abilityList c ))
               , Just $ listVFH "### Virtues and Flaws" $ vfList c
               , Just $ listPossessionsH $ characterPossessions c
               , characterBooksH c
               , jhlist ""
               ]
combatSheetH  :: Character -> Saga -> HList
combatSheetH  c saga = printCombatH saga c

-- | The books owned by the character.  The library of a covenant has
-- its own page, but books held by a character are listed on the
-- sheet.
characterBooksH :: Character -> Maybe HList
characterBooksH c = printPossessionsH "### Books"
                  $ filter isBook $ characterPossessions c

instance HOutput CharacterConcept where
   printH = conceptPrintH "/images/"
   printS cov = get >>= return . fromMaybe "/images/" . imagePath
                    >>= ( \ x -> return ( conceptPrintH x cov ) )

-- | Render the concept header of a character: the title, the
-- portrait, and the summary data of the concept.  The portrait is
-- rendered as a MyST image directive with the CSS class @portrait@;
-- the style sheet written by `ArM.IO.Write.writeStylesheet` floats
-- it in the running text at 40% of the page width, while the
-- @:width:@ option gives the same width in exports, such as PDF,
-- where the style sheet does not apply.
conceptPrintH :: String -> CharacterConcept -> Maybe HList
conceptPrintH dir c = Just $ HList ("# " ++ nm )
               $ [ img, hlist "" ]
              ++ filterNothing [ pp italic (narrative c), pp id (comment c) ]
              ++ [ dlMaybeH (show (charType c)) ( briefConcept c )
                 , dlMaybeH "Quirk" (  quirk c )
                 , dlMaybeH "Appearance" (  appearance c )
                 , dlMaybeH "Born" ( fmap show $ born c )
                 , dlMaybeH "Player" ( player c )
                 , fromMaybe (hlist "") ( printH $ charGlance c )
                 , fromMaybe (hlist "") ( printH $ charData c )
                 ]
          where img = maybe (hlist "") (hlist . f) (portrait c)
                f pt = intercalate "\n"
                     [ ":::{image} " ++ dir ++ pt
                     , ":alt: " ++ nm
                     , ":width: 40%"
                     , ":class: portrait"
                     , ":::" ]
                nm = fullConceptName c
                -- free-text paragraphs, italic for the narrative,
                -- omitted entirely when empty
                pp m xs | null xs = Nothing
                        | otherwise = Just $ paragraphsH (map m xs)

-- ** Combat

-- | Set the Combat Stats of the Character as an 'HList'
printCombatH :: Saga -> Character -> HList
printCombatH saga cs = HList "## Combat" (map hlist $ combatTable tab)
    where tab = computeCombatStats ( weaponsDB saga ) cs

-- | Render the combat stats as a markdown table: the header lines
-- followed by one line per weapon.
combatTable :: [CombatLine] -> [String]
combatTable xs = header ++ map combatLine xs
    where header = [ "| Weapon | Init | Atk | Def | Dam | Range | Load | Comment |"
                   , "|  :- |  -: |  -: |  -: |  -: |  -: |  -: | :- |"
                   ]

-- | Set a single line of the combat table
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
         f x = findSpellRecord db x
