{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Processing
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Basic processing on the basic types
--
-- These functions update constituent elements of complex objects,
-- using the same principles for covenants and characters.
--
-- 1. update the current advancement
-- 2. add validation objects to the current advancement
--
-- There are also a few simple convenience functions
--
-----------------------------------------------------------------------------
module ArM.Processing (
          addCovenantValidation
         , updateCovenantAdv
         , updateCharacterAdv
         , addCharacterValidation
         , setAdvancement
         , getAA
         , covenant
       ) where

import ArM.Story
import ArM.Trait
import ArM.Types.Harm
import ArM.Types.Advancement
import ArM.Helper

-- * Advancement management

-- | Apply the given function to the Covenant
updateCovenantAdv :: ( Augmented CovAdvancement -> Augmented CovAdvancement ) 
                  -> Covenant -> Covenant
updateCovenantAdv f s = g (mhead $ pastCovAdvancement s)
    where g Nothing = error "Updating non-existent covenant advancement"
          g (Just a) = s { pastCovAdvancement = f a:mtail (pastCovAdvancement s) }

-- | Add validation errors and notices to the covenant, i.e. to the
-- advancement currently being processed and stored at the head of past 
-- advancements.
addCovenantValidation :: [Validation] -> Covenant -> Covenant
addCovenantValidation val = updateCovenantAdv (addValidation val)

-- | Apply the given function to the Character
updateCharacterAdv :: ( Augmented Advancement -> Augmented Advancement ) 
                  -> Character -> Character
updateCharacterAdv f s = g (mhead $ pastAdvancement s)
    where g Nothing = error "Updating non-existent character advancement"
          g (Just a) = s { pastAdvancement = f a:mtail (pastAdvancement s) }

-- | Add validation errors and notices to the character, i.e. to the
-- advancement currently being processed and stored at the head of past 
-- advancements.
addCharacterValidation :: [Validation] -> Character -> Character
addCharacterValidation val = updateCharacterAdv (addValidation val)

-- | Replace the advancement currently being processed with the given one.
-- The current advancement is stored at the head of past advancements.
setAdvancement :: Augmented Advancement -> Character -> Character
setAdvancement aa ch = ch { pastAdvancement = aa:(mtail $ pastAdvancement ch) }

-- * Convenience functions

-- | Extract abilities and arts from a list of `ProtoTrait` objects.
getAA :: [ ProtoTrait ] -> [ ProtoTrait ]
getAA = filter ( f . protoTrait )
    where f (AbilityKey _) = True
          f (ArtKey _) = True
          f (SpellKey _ _ _) = True
          f _ = False

-- | The covenant where the given character is a member
covenant :: Character -> Maybe HarmKey
covenant = fmap CovenantKey . memberOf 
