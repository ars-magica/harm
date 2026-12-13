{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.Aging
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  Managing of character aging 
--
-- The module defines the `Age` trait and the `Aging` ProtoTrait.
-- The latter represents changes to `Age`, where all fields
-- are `Maybe` values since some fields will usually be left
-- unchanged.  The `Aging` object also has fields to record
-- the aging roll.
--
-----------------------------------------------------------------------------
module ArM.Trait.Aging ( Age(..)
                       , Aging, addYears
                       , advanceAge
                       , toAge
                       , agingLimit
                       , agingBonus
                       , defaultAging
                       , agingRoll
                       ) where

import Data.List ( intercalate )
import ArM.Helper
import ArM.Debug.Trace

import GHC.Generics
import Data.Aeson
import Data.Aeson.Extra
import Data.Maybe

-- | The `Age` type is a kind of character `Trait`.
data Age = Age
    { ageYears :: Int             -- ^ character age in years
    , apparentYounger :: Int      -- ^ difference between age and apparent age
    , ageLimit :: Int
    , longevityRitual :: Int      -- ^ Score of longevity ritual (LR), negative number means none
    , agingRollBonus :: Int       -- ^ Bonus to aging rolls (excluding LR)
    , ageComment :: [ String ]    -- ^ freeform comment
    } deriving (Show,Ord,Eq,Generic)
instance ToJSON Age where
    toJSON x = objectOmittingNull . catMaybes $
        [ pairIf (ageYears x /= 0) "age" (ageYears x)
        , pairIf (apparentYounger x /= 0) "apparentYounger" (apparentYounger x)
        , pairIf (ageLimit x /= 35) "ageLimit" (ageLimit x)
        , pairIf (longevityRitual x /= 0) "longevity" (longevityRitual x)
        , pairIf (agingRollBonus x /= 0) "agingRollBonus" (agingRollBonus x)
        , pairIf (not (null (ageComment x))) "comment" (ageComment x)
        ]
instance FromJSON Age where
    parseJSON = withObject "Age" $ \v -> Age
        <$> v .:? "age" .!= 0
        <*> v .:? "apparentYounger"  .!= 0
        <*> v .:? "ageLimit"  .!= 35
        <*> v .:? "longevity"  .!= 0
        <*> v .:? "agingRollBonus"  .!= 0
        <*> v `parseCollapsedList` "comment"  

defaultAging :: Aging
defaultAging = Aging
    { addYears       = 0
    , deltaYounger   = 0
    , agingRollDie   = Nothing
    , agingRoll      = Nothing
    , agingLimit     = Nothing
    , longevity      = Nothing
    , agingBonus     = Nothing
    , agingComment   = []
    }
-- | The `Aging` is a `ProtoTrait` representing changes to the
-- `Age` trait.
data Aging = Aging
    { addYears       :: Int
    , deltaYounger   :: Int   
        -- ^ Should be 1 when age changes and apparent age does not, otherwise 0
    , agingRollDie   :: Maybe Int    -- ^ aging roll die result
    , agingRoll      :: Maybe Int    -- ^ aging roll total
    , longevity      :: Maybe Int    -- ^ score of new longevity ritual
    , agingLimit     :: Maybe Int    -- ^ age when aging rolls are required
    , agingBonus     :: Maybe Int    -- ^ Bonus to aging rolls (excluding LR)
    , agingComment   :: [ String ]   -- ^ freeform comment
    } deriving (Ord,Eq,Generic)
instance ToJSON Aging where
    toJSON x = objectOmittingNull . catMaybes $
        [ pairIf (addYears x /= 0) "years" (addYears x)
        , pairIf (deltaYounger x /= 0) "apparentYounger" (deltaYounger x)
        , Just ("die" .= agingRollDie x)
        , Just ("roll" .= agingRoll x)
        , Just ("longevity" .= longevity x)
        , Just ("ageLimit" .= agingLimit x)
        , Just ("agingRollBonus" .= agingBonus x)
        , pairIf (not (null (agingComment x))) "comment" (agingComment x)
        ]
instance FromJSON Aging where
    parseJSON = withObject "Aging" $ \v -> Aging
        <$> v .:? "years"  .!= 0
        <*> v .:? "apparentYounger"  .!= 0
        <*> v .:? "die"  
        <*> v .:? "roll"  
        <*> v .:? "longevity"  
        <*> v .:? "ageLimit"  
        <*> v .:? "agingRollBonus"  
        <*> v `parseCollapsedList` "comment"  

instance Show Aging where
    show x = "Aging " ++ y ++ lr ++ roll ++ lim ++ b 
       ++ f (agingComment x)
       where y | 0 == yr = ""
               | otherwise = show yr ++ " years; apparent " 
                    ++ show (yr-del) ++ " years."
             yr = addYears x
             del = deltaYounger x
             lr | Just v <- longevity x = " LR " ++ show v ++ "; "
                | otherwise = ""
             lim | Just v <- agingLimit x = "(limit " ++ show v ++ ") "
                 | otherwise = ""
             b | Just v <- agingBonus x = "(bonus " ++ show v ++ ") "
                | otherwise = ""
             roll | Just v <- agingRoll x = "Rolled " ++ show v ++ " ("
                           ++ show (fromMaybe (-1) $ agingRollDie x) ++ ") "
                  | otherwise = " No roll. "
             f [] = ""
             f xs = " [" ++ intercalate ", " xs ++ "]"

advanceAge :: Aging -> Age -> Age
advanceAge ag x = trace "[advanceAge]"
                $ trace (show ag) 
                $ trace (show x)
                $ updateLR (longevity ag ) 
                $ updateABonus ( agingBonus ag )
                $ updateAge ( addYears ag )
                $ x { apparentYounger = apparentYounger x + del }
          where updateLR Nothing y = y
                updateLR (Just lr) y = y { longevityRitual = lr }
                updateABonus Nothing y = y
                updateABonus (Just b) y = y { agingRollBonus = agingRollBonus y + b }
                updateAge b y = y { ageYears = ageYears y + b }
                del = deltaYounger ag

toAge :: Aging -> Age
toAge ag = Age { ageYears = addYears ag
                , ageLimit = fromMaybe 35 $ agingLimit ag
                , apparentYounger = deltaYounger ag
                , longevityRitual = (fromMaybe 0 $ longevity ag)
                , agingRollBonus = ( fromMaybe 0 $ agingBonus ag ) 
                , ageComment = agingComment ag }
