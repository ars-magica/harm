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
                       , Aging
                       , AgingRoll(..)
                       , AgingOutcome(..)
                       , noAgingOutcome
                       , agingTable
                       , addYears
                       , deltaYounger
                       , agingRollDie
                       , agingRoll
                       , agingRolls
                       , agingCharacteristic
                       , crisisDie
                       , longevity
                       , crisisTable
                       , advanceAge
                       , toAge
                       , agingLimit
                       , agingBonus
                       , defaultAging
                       ) where

import Data.List ( intercalate )
import ArM.Helper
import ArM.Story.HarmObject ( StoryObject(..) )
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
    toJSON x = objectOmitting $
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
    , agingRolls     = []
    , agingCharacteristic = Nothing
    , crisisDie      = Nothing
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
    , agingRolls     :: [ AgingRoll ] -- ^ aging rolls for multi-year advancements
    , agingCharacteristic :: Maybe String
        -- ^ characteristic chosen for aging points from a single roll
    , crisisDie      :: Maybe Int
        -- ^ die of the crisis roll, required when the aging table gives a crisis
    } deriving (Ord,Eq,Generic)

-- | A single aging roll [ArM].  The result of the stress die is
-- given as 'rollDie';  the total of the roll is inferred from the
-- die and the character's aging roll bonus, but can be given
-- directly as 'rollTotal'.  For results of 10 to 12 on the aging
-- table, the player chooses the characteristic that takes the
-- aging point;  the choice is given as 'rollCharacteristic'.
-- A crisis, on totals of 13 and 22 or more, calls for a roll on
-- the crisis table, whose die is given as 'rollCrisisDie'.
data AgingRoll = AgingRoll
    { rollDie            :: Maybe Int    -- ^ result of the stress die
    , rollTotal          :: Maybe Int    -- ^ total of the aging roll
    , rollCharacteristic :: Maybe String -- ^ chosen characteristic
    , rollCrisisDie      :: Maybe Int    -- ^ die of the crisis roll
    } deriving (Ord,Eq,Generic)
instance ToJSON AgingRoll where
    toJSON x = objectOmitting $
        [ pairIf (isJust (rollDie x)) "die" (rollDie x)
        , pairIf (isJust (rollTotal x)) "roll" (rollTotal x)
        , pairIf (isJust (rollCharacteristic x)) "characteristic" (rollCharacteristic x)
        , pairIf (isJust (rollCrisisDie x)) "crisisDie" (rollCrisisDie x)
        ]
instance FromJSON AgingRoll where
    parseJSON = withObject "AgingRoll" $ \v -> AgingRoll
        <$> v .:? "die"
        <*> v .:? "roll"
        <*> v .:? "characteristic"
        <*> v .:? "crisisDie"

instance Show AgingRoll where
    show x = t ++ f (rollCharacteristic x) ++ cr (rollCrisisDie x)
      where t = case (rollTotal x, rollDie x) of
                  (Just r, Just d)  -> "Rolled " ++ show r ++ " (" ++ show d ++ ")"
                  (Just r, Nothing) -> "Rolled " ++ show r
                  (Nothing, Just d) -> "Die " ++ show d
                  (Nothing, Nothing) -> "No roll"
            f Nothing = ""
            f (Just c) = " in " ++ c
            cr Nothing = ""
            cr (Just d) = " crisis " ++ show d
instance ToJSON Aging where
    toJSON x = objectOmitting $
        [ pairIf (addYears x /= 0) "years" (addYears x)
        , pairIf (deltaYounger x /= 0) "apparentYounger" (deltaYounger x)
        , Just ("die" .= agingRollDie x)
        , Just ("roll" .= agingRoll x)
        , Just ("longevity" .= longevity x)
        , Just ("ageLimit" .= agingLimit x)
        , Just ("agingRollBonus" .= agingBonus x)
        , pairIf (not (null (agingRolls x))) "rolls" (agingRolls x)
        , pairIf (isJust (agingCharacteristic x)) "characteristic" (agingCharacteristic x)
        , pairIf (isJust (crisisDie x)) "crisisDie" (crisisDie x)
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
        <*> v .:? "rolls" .!= []
        <*> v .:? "characteristic"
        <*> v .:? "crisisDie"

instance Show Aging where
    show x = "Aging " ++ y ++ lr ++ roll ++ lim ++ b 
       ++ rrs ++ f (agingComment x)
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
             roll | Just v <- agingRoll x = " Rolled " ++ show v ++ " ("
                           ++ show (fromMaybe (-1) $ agingRollDie x) ++ ")"
                           ++ fc (agingCharacteristic x) ++ " "
                  | Just d <- agingRollDie x
                      = " Die " ++ show d ++ fc (agingCharacteristic x)
                            ++ cc (crisisDie x) ++ " "
                  | otherwise = " No roll. "
             fc Nothing = ""
             fc (Just c) = " in " ++ c
             cc Nothing = ""
             cc (Just d) = " crisis " ++ show d
             f [] = ""
             f xs = " [" ++ intercalate ", " xs ++ "]"
             rrs | null (agingRolls x) = ""
                 | otherwise = " Rolls: "
                     ++ intercalate ", " (map show (agingRolls x)) ++ "."

-- |
-- = The Aging Table

-- | The effect of an aging roll on the aging table [ArM].  Aging
-- points are given per characteristic;  a crisis calls for the
-- Decrepitude and Crisis rules to be applied by hand.
data AgingOutcome = AgingOutcome
    { agingApparent   :: Int                -- ^ years the apparent age falls behind
    , agingPointList  :: [ (String, Int) ]  -- ^ aging points per characteristic
    , agingCrisis     :: Bool               -- ^ does the roll cause a crisis
    } deriving (Ord,Eq,Show)

-- | An aging roll with no effect beyond the passing of a year.
noAgingOutcome :: AgingOutcome
noAgingOutcome = AgingOutcome 0 [] False

-- | The aging table [ArM]:  the effect of the total of an aging
-- roll.  A total of 2 or less means no apparent aging;  3 or more
-- that the apparent age increases by a year.  Results of 10 to 12
-- give one aging point in a characteristic chosen by the player,
-- and are resolved by the caller;  the named characteristics are
-- those of the remaining rows of the table.  Totals of 13 and 22
-- or more are crises.
agingTable :: Int           -- ^ total of the aging roll
           -> AgingOutcome
agingTable r
   | r <= 2  = AgingOutcome 1 [] False
   | r <= 9  = noAgingOutcome
   | r <= 12 = noAgingOutcome
   | r == 13 = AgingOutcome 0 [] True
   | r == 14 = pt "Qik"
   | r == 15 = pt "Sta"
   | r == 16 = pt "Per"
   | r == 17 = pt "Pre"
   | r == 18 = AgingOutcome 0 [ ("Str",1), ("Sta",1) ] False
   | r == 19 = AgingOutcome 0 [ ("Dex",1), ("Qik",1) ] False
   | r == 20 = AgingOutcome 0 [ ("Com",1), ("Pre",1) ] False
   | r == 21 = AgingOutcome 0 [ ("Int",1), ("Per",1) ] False
   | otherwise = AgingOutcome 0 [] True
   where pt c = AgingOutcome 0 [ (c,1) ] False

-- | The Crisis table [ArM]:  the effect of the total of the crisis
-- roll made when the aging table gives a crisis.  The outcome is
-- reported on the character sheet;  surviving an illness is a
-- matter for the storyguide.
crisisTable :: Int            -- ^ total of the crisis roll
            -> String
crisisTable r
   | r <= 8  = "Bedridden for a week."
   | r <= 14 = "Bedridden for a month."
   | r == 15 = "Minor illness:  Stamina stress roll of 3+ or CrCo 20 to survive."
   | r == 16 = "Serious illness:  Stamina stress roll of 6+ or CrCo 25 to survive."
   | r == 17 = "Major illness:  Stamina stress roll of 9+ or CrCo 30 to survive."
   | r == 18 = "Critical illness:  Stamina stress roll of 12+ or CrCo 35 to survive."
   | otherwise = "Terminal illness:  CrCo 40 required to survive."

advanceAge :: Aging -> Age -> Age
advanceAge ag x = trace "[advanceAge]"
                $ trace (show ag) 
                $ trace (show x)
                $ updateLR (longevity ag ) 
                $ updateABonus ( agingBonus ag )
                $ updateAge ( addYears ag )
                $ addComments (comment ag)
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

-- | The 'Age' trait carries its comment in the standard way, though
-- it has no narrative of its own.
instance StoryObject Age where
    name _ = "Age"
    comment = ageComment
    addComment s x = x { ageComment = s:comment x }

-- | The aging change carries a comment in the standard way, which
-- 'advanceAge' adds to the 'Age' trait it advances.
instance StoryObject Aging where
    name _ = "Aging"
    comment = agingComment
