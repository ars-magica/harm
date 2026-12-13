{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Story
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Types to handle the narrative and temporal aspects of stories.
-- 
-- This module includes the calendar as well as the `StoryObject` class
-- which supports narrative text.  It also includes the `HarmObject` class
-- for more generic story objects.
--
-----------------------------------------------------------------------------
module ArM.Story ( Story(..)
                 , StoryObject(..)
                 , SeasonTime(..)
                 , Season(..)
                 , parseSeasonTime
                 , seasonNext
                 , seasonPrev
                 , (>*)
                 , Timed(..)
                 , showKey
                 , gameSeason
                 , HarmKey(..)
                 , HarmObject(..)
                 , KeyObject(..)
                 , Countable(..)
                 , compareKey
                 ) where

import ArM.Story.Calendar
import ArM.Story.HarmObject
import ArM.Helper
import Data.Aeson 
import Data.Aeson.Extra
import GHC.Generics

data Story = Story 
         { storySeason :: SeasonTime
         , storyTitle :: String
         , storyNarrative :: [ String ]
         , storyComment :: [ String ]
         , storySQ :: Maybe Int
       }  deriving (Eq,Generic,Show)

instance Timed Story where
    season = storySeason

-- | The keys are those read by the parser:  season, title,
-- narrative, comment, and SQ.  Optional fields with their default
-- value are left out of the output.
instance ToJSON Story where
    toJSON s = objectOmitting $
        [ pairIf (storySeason s /= NoTime) "season" (storySeason s)
        , pairIf (storyTitle s /= "") "title" (storyTitle s)
        , pairIf (not (null (storyNarrative s))) "narrative" (storyNarrative s)
        , pairIf (not (null (storyComment s))) "comment" (storyComment s)
        , Just ("SQ" .= storySQ s)
        ]

instance FromJSON Story where
    parseJSON = withObject "Story" $ \v -> Story
        <$> v .:? "season" .!= NoTime
        <*> v .:? "title" .!= ""
        <*> v `parseCollapsedList` "narrative" 
        <*> v `parseCollapsedList` "comment" 
        <*> v .:? "SQ" 


instance StoryObject Story where
   name = storyTitle
   setName n x = x { storyTitle = n }
   narrative = storyNarrative
   comment = storyComment
   addNarrative s x = x { storyNarrative = s:storyNarrative x }
   addComment s x = x { storyComment = s:storyComment x }
