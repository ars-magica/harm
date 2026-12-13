{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Harm.Covenant
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Types to represent Covenants and functions for advancement.
--
-- Covenants use the `CovAdvancement` type from `ArM.Types.Advancement` with
-- some code shared with characters.  The code to advance a single step, as
-- well as the `covGen` function advancing to Game Start, are included here.
--
-- InGame advancement must be done jointly for all characters and covenants,
-- and this is handled by the `ArM.Advancement` module.
--
-----------------------------------------------------------------------------
module ArM.Types.Harm.Covenant ( 
           -- * The Covenant Type
           Covenant(..)
           , CovenantConcept(..)
           , findCov
           ) where

import GHC.Generics
import Data.Aeson
import Data.Aeson.Extra
import Data.Maybe

import ArM.Trait
import ArM.Types.Advancement
import ArM.Types.Harm.Character
import ArM.Story
import ArM.Helper
import Data.KeyPair

-- * Covenant Tybe

-- | A Covenant consists of a state and a timeless concept, as well as
-- lists of advancement which define the evolution of states
data Covenant = Covenant 
         { covenantConcept :: CovenantConcept
         , covTime :: SeasonTime
         , covenFolkID :: [ HarmKey ]
         , caTraits :: [ OtherTrait ]
         , reputations :: [ Reputation ]
         , boonhook :: [ VF ]
         , possessions :: [ Possession ]
         , labs :: [ Lab ]
         , pastCovAdvancement :: [ Augmented CovAdvancement ]
         , futureCovAdvancement :: [ CovAdvancement ]
         , covenantDesign :: [ CovAdvancement ]
         , covenantPregame :: [ Augmented CovAdvancement ]
       }  deriving (Eq,Generic,Show)

instance Timed Covenant where
    season = covTime

instance ToJSON Covenant where
    toJSON x = objectOmitting $
        [ Just ("concept" .= covenantConcept x)
        , pairIf (not (null (covenantDesign x)))
                "pregameAdvancement" (covenantDesign x)
        , pairIf (not (null (futureCovAdvancement x)))
                "futureAdvancement" (futureCovAdvancement x)
        ]
-- | The covenant file records the concept and the advancement, and
-- nothing else:  the state of the covenant is inferred by applying
-- the design to the empty covenant, in `covGen`, and by the in-game
-- advancement thereafter.  The keys mirror the character file.
instance FromJSON Covenant where
    parseJSON = withObject "Covenant" $ \v -> Covenant
        <$> v .: "concept"
        <*> pure GameStart
        <*> pure []
        <*> pure []
        <*> pure []
        <*> pure []
        <*> pure []
        <*> pure []
        <*> pure []
        <*> v .:? "futureAdvancement" .!= []
        <*> v .:? "pregameAdvancement" .!= []
        <*> pure []

instance BookLookup Covenant where
   lookupBook k = lookupBook k . possessions

instance KeyObject Covenant where
    harmKey = CovenantKey . name

instance HarmObject Covenant 

-- | StoryObject features belong to the immutable `CovenantConcept`
-- and thus the setters do nothing.
instance StoryObject Covenant where
    name = name . covenantConcept
    narrative = narrative . covenantConcept
    comment = comment . covenantConcept

-- | The concept is considered immutable and thus the setters do nothing.
instance StoryObject CovenantConcept where
    name = covName 
    narrative = covNarrative 
    comment = covComment 

-- | The covenant concept is the timeless features of the covenant,
-- as compared to the state which advances over time.
data CovenantConcept = CovenantConcept 
         { covName :: String
         , covConcept :: Maybe String
         , covNarrative :: [ String ]
         , covComment :: [ String ]
         , covFounded :: Maybe Int
         , covAppearance :: Maybe String
         , covTribunal :: Maybe String
         , covData :: KeyPairList
       }  deriving (Eq,Generic)

instance ToJSON CovenantConcept where
    toJSON x = objectOmitting $
        [ Just ("name" .= covName x)
        , Just ("concept" .= covConcept x)
        , pairIf (not (null (covNarrative x))) "description" (covNarrative x)
        , pairIf (not (null (covComment x))) "comment" (covComment x)
        , Just ("founded" .= covFounded x)
        , Just ("appearance" .= covAppearance x)
        , Just ("tribunal" .= covTribunal x)
        , pairIf (covData x /= KeyPairList []) "data" (covData x)
        ]

instance FromJSON CovenantConcept where
    parseJSON = withObject "CovenantConcept" $ \v -> CovenantConcept
        <$> v .: "name"
        <*> v .:? "concept"
        <*> v `parseCollapsedList` "description"
        <*> v `parseCollapsedList` "comment"
        <*> v .:? "founded"
        <*> v .:? "appearance"
        <*> v .:? "tribunal"
        <*> v .:? "data" .!= KeyPairList []

instance Show CovenantConcept where
   show c = covName c ++ " covenant (est. " ++ sf (covFounded c) ++ ") "
         ++ (fromMaybe "" $ covConcept c) ++ "\n"
         ++ ( show $ covData c )
    where sf Nothing = "-"
          sf (Just x ) = show x






-- * Convenience Functions

-- |
-- Find the character's covenant from a list.
-- The covenant is identified by checking if the character is
-- listed as a member (covenFolkID).
findCov :: Character -> [Covenant] -> Maybe Covenant
findCov ch cs = mhead xs
    where xs = filter (`hasMember` ch) cs

-- |
-- Does the covenant have the character as a member?
hasMember :: Covenant -> Character -> Bool
hasMember cov ch = (harmKey ch) `elem` (covenFolkID cov)
   


