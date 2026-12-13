{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Harm.Character
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Types to represent Characters and functions for advancement.
--
-- This module contains types to process characters, including 
-- persistence in JSON and advancement.
--
-----------------------------------------------------------------------------
module ArM.Types.Harm.Character (
          Character(..)
         , CharacterType(..)
         , CharacterConcept(..)
         , fullConceptName
       ) where

import GHC.Generics
import Data.Aeson
import Data.Aeson.Extra ( parseCollapsedList )

import Data.KeyPair

import ArM.Types.Advancement
import ArM.Trait
import ArM.Story
import ArM.Helper


-- |
-- = Character

-- | The Character object includes both state information and
-- timeless concept information, as well as the advancements
-- defining the evolution through states.
data Character = Character 
    { charID :: String              -- ^ character ID, used to cross-reference
    , concept :: CharacterConcept   -- ^ concept is the timeless features of the character
    , charTime :: SeasonTime        -- ^ last season advanced
    , memberOf :: Maybe String      -- ^ covenant ID where the character resides
    , traits :: [ Trait ]           -- ^ traits is the main state of the character
    , entryTime :: SeasonTime       -- ^ First season the character is in play
    , pregameDesign :: [ Augmented Advancement ]    -- ^ chargen already processed
    , pregameAdvancement :: [ Advancement ]        -- ^ chargen left to process
    , pastAdvancement :: [ Augmented Advancement ]  -- ^ past advancement (in game), most recent first
    , futureAdvancement :: [ Advancement ]         -- ^ future advancement (in game), next one firstk
    }  deriving (Eq,Generic)

instance HarmObject Character 
instance StoryObject Character where
    name = fullConceptName . concept
    narrative = narrative . concept
    comment = comment . concept

-- | The concept is considered immutable and thus the setters do
-- nothing;  the covenant concept is handled the same way.
instance StoryObject CharacterConcept where
    name = fullConceptName
    narrative = charNarrative
    comment = charComment

instance Show Character where
   show = show . concept 

instance ToJSON Character where
    toJSON x = objectOmitting $
        [ Just ("charID" .= charID x)
        , Just ("concept" .= concept x)
        , pairIf (charTime x /= NoTime) "season" (charTime x)
        , Just ("memberOf" .= memberOf x)
        , pairIf (not (null (traits x))) "traits" (traits x)
        , pairIf (entryTime x /= NoTime) "entryTime" (entryTime x)
        , pairIf (not (null (pregameDesign x))) "pregameDesign" (pregameDesign x)
        , pairIf (not (null (pregameAdvancement x))) "pregameAdvancement" (pregameAdvancement x)
        , pairIf (not (null (pastAdvancement x))) "pastAdvancement" (pastAdvancement x)
        , pairIf (not (null (futureAdvancement x))) "futureAdvancement" (futureAdvancement x)
        ]

instance FromJSON Character where
    parseJSON = withObject "Character" $ \v -> Character
        <$> v .: "charID"
        <*> v .: "concept"
        <*> fmap parseSeasonTime ( v .:? "season" )
        <*> v .:? "memberOf" 
        <*> fmap maybeList ( v .:? "traits" )
        <*> v .:? "entryTime" .!= NoTime
        <*> v .:? "pregameDesign" .!= []
        <*> v .:? "pregameAdvancement" .!= []
        <*> v .:? "pastAdvancement" .!= []
        <*> v .:? "futureAdvancement" .!= []


-- == Name and identity

instance KeyObject Character where
    harmKey = CharacterKey . charID

-- | Return the name of the character as a string, including house affiliation
-- if defined.
fullConceptName :: CharacterConcept -> String
fullConceptName c = charName c ++ (f $ house c)
      where f Nothing = ""
            f (Just x) | take 2 x == "ex" = " " ++ x
                       | otherwise  = " ex " ++ x

instance Timed Character where
    season = charTime 

-- |
-- = CharacterConcept


-- | The CharacterType distinguishes between Magus, Companion, and Grog.
-- One may want to extend it for magic and faerie charaacters as well as
-- NPCs.
data CharacterType = Magus | Companion | Grog
       deriving (Eq,Generic,Show)
instance ToJSON CharacterType
instance FromJSON CharacterType


-- | The CharacterConcept is the timeless information about the character.
data CharacterConcept = CharacterConcept 
         { charName :: String
         , charType :: CharacterType     -- ^ Magus, Companion or Grog. 
         , briefConcept :: Maybe String
         , charNarrative :: [ String ]
         , charComment :: [ String ]
         , quirk :: Maybe String
         , appearance :: Maybe String
         , born :: Maybe Int             -- ^ Year of Birth
         , player :: Maybe String        -- ^ player responsible for the character
         , house :: Maybe String         -- ^ Hermetic House or similar affiliation
         , portrait :: Maybe String      -- ^ image file name (portrait)
         , charGlance :: KeyPairList
         , charData :: KeyPairList
       }  deriving (Eq,Generic)

instance ToJSON CharacterConcept where
    toJSON x = objectOmitting $
        [ Just ("name" .= charName x)
        , Just ("charType" .= charType x)
        , Just ("concept" .= briefConcept x)
        , pairIf (not (null (charNarrative x))) "description" (charNarrative x)
        , pairIf (not (null (charComment x))) "comment" (charComment x)
        , Just ("quirk" .= quirk x)
        , Just ("appearance" .= appearance x)
        , Just ("born" .= born x)
        , Just ("player" .= player x)
        , Just ("house" .= house x)
        , Just ("portrait" .= portrait x)
        , pairIf (charGlance x /= KeyPairList []) "charGlance" (charGlance x)
        , pairIf (charData x /= KeyPairList []) "charData" (charData x)
        ]

instance FromJSON CharacterConcept where
    parseJSON = withObject "CharacterConcept" $ \v -> CharacterConcept
        <$> v .: "name"
        <*> v .: "charType"
        <*> v .:? "concept"
        <*> v `parseCollapsedList` "description"
        <*> v `parseCollapsedList` "comment"
        <*> v .:? "quirk"
        <*> v .:? "appearance"
        <*> v .:? "born"
        <*> v .:? "player"
        <*> v .:? "house"
        <*> v .:? "portrait"
        <*> v .:? "charGlance" .!= KeyPairList []
        <*> v .:? "charData"   .!= KeyPairList []

instance Show CharacterConcept where
   show c = fullConceptName c ++ "\n"
         ++ ( show $ charGlance c ) ++ ( show $ charData c )

