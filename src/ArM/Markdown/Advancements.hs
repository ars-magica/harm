-- The HOutput instances in this module are deliberate orphans: the
-- class lives in ArM.Markdown.Output and the types in ArM.Types.*, and
-- this module is where the rendering of this domain belongs.
{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Markdown.Advancements
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  'HOutput' instances and helpers for advancements.
--
-- This module renders the advancement log of a character
-- ('advancementH' and 'designH') and the advancement types
-- themselves, including the validation messages.
--
-----------------------------------------------------------------------------
module ArM.Markdown.Advancements (
          advancementH
         , designH
       ) where

import Data.List ( intercalate )
import Data.HList
import ArM.Markdown.Output
import ArM.Markdown.Traits ()
import ArM.Markdown.HList
import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Trait
import ArM.Story
import ArM.Helper

instance HOutput Validation where
   printH (Validated x) = jhlist $ "Validated: " ++ x
   printH (ValidationError x) = jhlist $ "**Error:** " ++ x
   printH (ValidationWarning x) = jhlist $ "*Warning:* " ++ x

instance HOutput Advancement where
   printH a = Just $ indentList $ HList (name a) $ narrativeH a ++ commentH a
            ++ filterNothing [ usesString ]
            ++ filterNothing ( map printH $ changes a )
         -- the changes join the advancement bullet directly, for
         -- an empty bullet cannot interrupt the paragraph above it
         where usesString | u == [] = Nothing
                          | otherwise = jhlist $ "Uses: " ++ intercalate ", " u
               u = map show $ readsBook a

-- | Render the advancement log.
-- This is two lists of past and future advancement objects
advancementH :: Character -> HList
advancementH c = HList "" [ HList "## Past Advancement" $ map augAdvH as
                          , HList "## Future Advancement" $ filterNothing $ map printH bs
                          ]
   where as = pastAdvancement c
         bs = futureAdvancement c

-- | Render the char gen design.
-- This is a list of all the pregame advancement objects.
designH :: Character -> Maybe HList
designH c  | as == [] = Nothing
            | otherwise = Just $ HList "## Game start design" $ map augAdvH as
            where as = pregameDesign c

augAdvH :: Augmented Advancement -> HList
augAdvH a' = indentList $ HList ( name a ) $ narrativeH a ++ commentH a
           ++ filterNothing
           [ fmap (hlist . ("Reads "++) . name ) $ bookRead a
           , chnl
           , infl
           , Just $ HList "Validation" $ filterNothing $ map printH $ validation a'
           ]
      where inf = sortTraits $ changes $ inferredAdv a'
            chn = sortTraits $ changes $ explicitAdv a'
            a = contractAdvancement a'
            chnl | chn == [] = Nothing
                 | otherwise = Just $ HList "Changing traits" $ filterNothing $ map printH chn
            infl | inf == [] = Nothing
                 | otherwise = Just $ HList "Inferred traits" $ filterNothing $ map printH inf

instance (HOutput a, ContractAdvancement a)
      => HOutput (Augmented a) where
   printH = printH . contractAdvancement
instance HOutput CovAdvancement where
   printH ad = g $ sls ++ f ch
      where ch = printCovChangesH ad
            sls = filterNothing $ map printH $ caStory ad
            f [] = []
            f xs = [ HList "Changes" xs ]
            g [] = Nothing
            g xs = Just $ HList "" xs

instance HOutput Story where
   printH story = Just $ HList ( storyTitle story ++ sq (storySQ story) )
                $ narrativeH story ++ commentH story
      where sq Nothing = " (no source quality)"
            sq (Just x) = " (SQ " ++ show x ++ ")"

printCovChangesH :: CovAdvancement -> [ HList ]
printCovChangesH a = filterNothing [ j, lv, bh, acq, lst ]
     where j | joining a == [] = Nothing
             | otherwise = jhlist $  "joining: " ++ intercalate ", " (map show $ joining a)
           lv | leaving a == [] = Nothing
              | otherwise = jhlist $  "leaving: " ++ intercalate ", " (map show $ leaving a)
           bh | bhChanges a == [] = Nothing
              | otherwise = jhlist $  "boonhook: " ++ intercalate ", " (map name $ bhChanges a)
           acq | acquired a == [] = Nothing
               | otherwise = jhlist $  "acquired: " ++ intercalate ", " (map name $ acquired a)
           lst | lost a == [] = Nothing
               | otherwise = jhlist $  "lost: " ++ intercalate ", " (map name $ lost a)
