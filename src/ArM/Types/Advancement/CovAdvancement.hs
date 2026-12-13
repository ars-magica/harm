{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Advancement.CovAdvancement
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The `CovAdvancement` type for covenant advancement.
--
-- A `CovAdvancement` is the changes made to a covenant in one season
-- or development stage.  Inferred changes are merged into the
-- explicit ones by `contractAdvancement`, whose instance is defined
-- in "ArM.Types.Advancement" next to the corresponding instance for
-- `Advancement`.
--
-----------------------------------------------------------------------------
module ArM.Types.Advancement.CovAdvancement (
          CovAdvancement(..)
         , noCovAdvancement
       ) where

import ArM.Helper
import ArM.Story
import ArM.Trait

import Data.Aeson
import Data.Aeson.Extra
import GHC.Generics

-- | Advancement (changes) to a covenant.
data CovAdvancement = CovAdvancement 
     { caSeason :: SeasonTime    -- ^ season or development stage
     , caStory :: [ Story ]   -- ^ freeform description of the activities
     , caChanges :: [ OtherTrait ]
     , newTraits :: [ OtherTrait ]
     , bhChanges :: [ VF ]
     , joining :: [ HarmKey ]
     , leaving :: [ HarmKey ]
     , bookFile :: Maybe String
     , acquired :: [ Possession ]
     , lost :: [ Possession ]
     , newLabs :: [ Lab ]
     , caType :: String
     }
   deriving (Eq,Generic,Show)


-- | Empty `CovAdvancement` object for use as a default
noCovAdvancement :: CovAdvancement
noCovAdvancement = CovAdvancement NoTime [] [] [] [] [] [] Nothing [] [] [] "No Advancement"

instance ToJSON CovAdvancement where
    toJSON a = objectOmitting $
        [ pairIf (caSeason a /= NoTime) "season" (caSeason a)
        , pairIf (not (null (caStory a))) "story" (caStory a)
        , pairIf (not (null (caChanges a))) "changes" (caChanges a)
        , pairIf (not (null (newTraits a))) "traits" (newTraits a)
        , pairIf (not (null (bhChanges a))) "boonhook" (bhChanges a)
        , pairIf (not (null (joining a))) "joining" (keys joining a)
        , pairIf (not (null (leaving a))) "leaving" (keys leaving a)
        , Just ("bookFile" .= bookFile a)
        , pairIf (not (null (acquired a))) "acquired" (acquired a)
        , pairIf (not (null (lost a))) "lost" (lost a)
        , pairIf (not (null (newLabs a))) "labs" (newLabs a)
        , pairIf (caType a /= "In Game") "type" (caType a)
        ]
      -- joining and leaving hold character keys, which are read
      -- from a plain list of strings
      where keys f x = [ s | CharacterKey s <- f x ]
instance FromJSON CovAdvancement where
    parseJSON = withObject "CovAdvancement" $ \v -> CovAdvancement
        <$> fmap parseSeasonTime ( v .:? "season" )
        <*> v `parseCollapsedList` "story" 
        <*> v `parseCollapsedList` "changes" 
        <*> v `parseCollapsedList` "traits" 
        <*> v `parseCollapsedList` "boonhook" 
        <*> fmap ( map CharacterKey ) ( v `parseCollapsedList` "joining" )
        <*> fmap ( map CharacterKey ) ( v `parseCollapsedList` "leaving" )
        <*> v .:? "bookFile"
        <*> v `parseCollapsedList` "acquired"
        <*> v `parseCollapsedList` "lost"
        <*> v `parseCollapsedList` "labs"
        <*> v .:? "type" .!= "In Game"

instance Timed CovAdvancement where
   season = caSeason
