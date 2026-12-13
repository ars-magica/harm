{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.Lab
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Types to represent the laboratory and sanctum of a magus
--
--
-----------------------------------------------------------------------------
module ArM.Trait.Lab (
          Lab(..)
         , LabState(..)
         , LabVirtue(..)
         , LabBonus(..)
         , totalBonus
         , safety
         , gq
         , health
         , warping
         , getLabArt
         , usedSize
         , baseSafety
         , labVirtueLimit
         , labSafety
       ) where

import GHC.Generics
import Data.Aeson
import Data.Aeson.Extra
import Data.Maybe
import Data.List

import ArM.Helper
import ArM.Story

-- import ArM.Debug.Trace


data Lab = Lab 
         { labName :: String
         , labDescription :: [ String ]
         , labComment :: [ String ]
         , labState :: LabState
         -- , pastLabAdvancement :: [ LabAdvancement ]
         -- , futureLabAdvancement :: [ LabAdvancement ]
       }  deriving (Eq,Generic,Show)
instance Ord Lab where
    compare = compareKey

instance ToJSON Lab where
    toJSON x = objectOmittingNull . catMaybes $
        [ Just ("name" .= labName x)
        , pairIf (not (null (labDescription x))) "narrative" (labDescription x)
        , pairIf (not (null (labComment x))) "comment" (labComment x)
        , pairIf (labState x /= defaultLabState) "state" (labState x)
        ]
instance FromJSON Lab where
    parseJSON = withObject "Lab" $ \v -> Lab
        <$> v .: "name"
        <*> v `parseCollapsedList` "narrative" 
        <*> v `parseCollapsedList` "comment"
        <*> v .:? "state" .!= defaultLabState
        -- <*> v .:? "history" .!= []
        -- <*> v .:? "plan" .!= []

instance KeyObject Lab where
    harmKey = LabKey . labName

instance Timed Lab where
    season = labTime . labState
instance HarmObject Lab 
instance StoryObject Lab where
    name = labName 
    narrative = labDescription 
    comment = labComment 
    addNarrative s x = x { labDescription = s:labDescription x }
    addComment s x = x { labComment = s:labComment x }

-- |
-- = LabState Object

data LabState = LabState 
         { labTime :: SeasonTime
         , labVirtues :: [ LabVirtue ]
         , labRefinement :: Int 
         , labAura :: Int 
         , labSize :: Int 
       }  deriving (Eq,Generic,Show)

defaultLabState :: LabState 
defaultLabState = LabState 
         { labTime = GameStart
         , labVirtues = []
         , labRefinement = 0
         , labAura = 0
         , labSize = 0
       }  

instance ToJSON LabState where
    toJSON x = objectOmittingNull . catMaybes $
        [ pairIf (labTime x /= GameStart) "season" (labTime x)
        , pairIf (not (null (labVirtues x))) "virtues" (labVirtues x)
        , pairIf (labRefinement x /= 0) "refinement" (labRefinement x)
        , pairIf (labAura x /= 0) "aura" (labAura x)
        , pairIf (labSize x /= 0) "size" (labSize x)
        ]
instance FromJSON LabState where
    parseJSON = withObject "LabState" $ \v -> LabState
        <$> v .:? "season" .!= GameStart
        <*> v .:? "virtues" .!= []
        <*> v .:? "refinement" .!= 0
        <*> v .:? "aura" .!= 0
        <*> v .:? "size" .!= 0

data LabVirtue = LabVirtue 
     { labVirtueName :: String
     , labVirtueDetail :: String
     , labVirtueDescription :: [ String ]
     , labVirtueBonus :: [ LabBonus ]
     , labVirtueCost :: Int
     , labVirtueMechanics :: String
     , labVirtueComment :: [ String ]
     }  deriving (Eq,Generic,Show)

instance StoryObject LabVirtue where
    name = labVirtueName 
    narrative = labVirtueDescription 
    comment = labVirtueComment 
    addNarrative s x = x { labVirtueDescription = s:narrative x }
    addComment s x = x { labVirtueComment = s:comment x }

instance ToJSON LabVirtue where
    toJSON x = objectOmittingNull . catMaybes $
        [ Just ("name" .= labVirtueName x)
        , pairIf (labVirtueDetail x /= "") "detail" (labVirtueDetail x)
        , pairIf (not (null (labVirtueDescription x))) "narrative" (labVirtueDescription x)
        , pairIf (not (null (labVirtueBonus x))) "bonus" (labVirtueBonus x)
        , pairIf (labVirtueCost x /= 0) "cost" (labVirtueCost x)
        , pairIf (labVirtueMechanics x /= "") "mechanics" (labVirtueMechanics x)
        , pairIf (not (null (labVirtueComment x))) "comment" (labVirtueComment x)
        ]
instance FromJSON LabVirtue where
    parseJSON = withObject "LabVirtue" $ \v -> LabVirtue
        <$> v .: "name" 
        <*> v .:? "detail" .!= ""
        <*> v `parseCollapsedList` "narrative" 
        <*> v .:? "bonus" .!= []
        <*> v .:? "cost" .!= 0
        <*> v .:? "mechanics" .!= ""
        <*> v `parseCollapsedList` "comment" 
instance ToJSON LabBonus where
    toJSON x = objectOmittingNull . catMaybes $
        [ Just ("name" .= labTrait x)
        , pairIf (labSpecialisation x /= "") "specialisation" (labSpecialisation x)
        , pairIf (labScore x /= 0) "score" (labScore x)
        ]
instance FromJSON LabBonus where
    parseJSON = withObject "LabBonus" $ \v -> LabBonus
        <$> v .: "name" 
        <*> v .:? "specialisation" .!= ""
        <*> v .:? "score" .!= 0

data LabBonus = LabBonus 
     { labTrait :: String
     , labSpecialisation :: String
     , labScore :: Int
     }  deriving (Eq,Generic)
instance Show LabBonus where
   show (LabBonus "Art" s score) = s ++ " " ++ showSigned score
   show (LabBonus "Activity" s score) = s ++ " " ++ showSigned score
   show (LabBonus s _ score) = s ++ " " ++ showSigned score


-- * Auxiliary functions

(<%) :: LabBonus -> LabBonus -> Bool
(<%) a b | labTrait a < labTrait b = True
         | labTrait b < labTrait a = False
         | labSpecialisation a < labSpecialisation b = True
         | labSpecialisation b < labSpecialisation a = False
         | otherwise = False
lbOrd :: LabBonus -> LabBonus -> Ordering
lbOrd a b | a <% b = LT
          | b <% a = GT
          | otherwise = EQ

-- * Advancement and Traits

-- | Advancement (changes) to a covenant.
--
-- This is not currently used.
data LabAdvancement = LabAdvancement 
     { labSeason :: SeasonTime    -- ^ season or development stage
     , labNarrative :: [String]   -- ^ freeform description of the activities
     , acquireVirtue :: [ LabVirtue ]
     , loseVirtue :: [ LabVirtue ]
     , newSize :: Maybe Int
     , labRefine :: Int
     }
   deriving (Eq,Generic,Show)
-- * Access function to lab traits
--
-- ** Basic traits

mergeBonus :: [ LabBonus ] -> [ LabBonus ] -> [ LabBonus ]
mergeBonus [] ys = ys
mergeBonus xs [] = xs
mergeBonus (x:xs) (y:ys) | x <% y = x:mergeBonus xs (y:ys)
                         | y <% x = y:mergeBonus (x:xs) ys
                         | otherwise = f x y:mergeBonus xs ys
    where f a b = a { labScore = labScore a + labScore b }

totalBonus' :: [ LabVirtue ] -> [ LabBonus ]
totalBonus' = foldl mergeBonus [] . map (sortBy lbOrd . labVirtueBonus)

totalBonus :: Lab -> [ LabBonus ]
totalBonus = totalBonus' . labVirtues . labState

artSpecialisations  :: Lab -> [ LabBonus ]
artSpecialisations  = filter ( (=="Art") . labTrait ) . totalBonus
getLabScore :: String -> Lab -> Int
getLabScore s = fromMaybe 0 . fmap labScore . find ( (==s) . labTrait ) . totalBonus
safety  :: Lab -> Int
safety  = getLabScore "Safety"
gq  :: Lab -> Int
gq  = getLabScore "General Quality"
health  :: Lab -> Int
health  = getLabScore "Health"
warping  :: Lab -> Int
warping  = getLabScore "Warping"
getLabArt :: String -> Lab -> Int
getLabArt s = fromMaybe 0 . fmap labScore . find ( (==s) . labSpecialisation ) . artSpecialisations

-- ** Derived stats

usedSize :: Lab -> Int
usedSize = sum . map labVirtueCost . labVirtues . labState

occupiedSize :: Lab -> Int
occupiedSize lab = usedSize lab - labRefinement (labState lab)

baseSafety :: Lab -> Int
baseSafety lab = labRefinement st - max (occupiedSize lab) 0
   where st = labState lab

labVirtueLimit :: Lab -> Int
labVirtueLimit lab = labSize st + labRefinement st
   where st = labState lab

labSafety :: Lab -> Int
labSafety lab = baseSafety lab + safety lab
