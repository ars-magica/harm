{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Trait.Weapon
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
-- 
-- Description :  Types for Weapon and Armour tables
--
--
-----------------------------------------------------------------------------
module ArM.Trait.Weapon (
          Weapon(..)
         , Armour(..)
       ) where

import ArM.Helper
import GHC.Generics
import Data.Aeson
import Data.Maybe ( catMaybes )

data Weapon = Weapon
    { weaponName :: String
    , weaponAbility :: String
    , weaponInit :: Int
    , atk :: Maybe Int
    , def :: Maybe Int
    , dam :: Maybe Int
    , str :: Maybe Int
    , range :: Maybe Int
    , load ::  Int
    , weaponCost :: String
    } deriving ( Show, Ord, Eq, Generic )
data Armour = Armour
    { armourName :: String
    , armourLoad :: Int
    , armourProtection :: Int
    , armourCost :: String
    } deriving ( Show, Ord, Eq, Generic )

instance FromJSON Weapon where
    parseJSON = withObject "Weapon" $ \v -> Weapon
        <$> v .:? "name" .!= ""
        <*> v .:? "ability" .!= ""
        <*> v .:? "init" .!= 0
        <*> v .:? "atk"
        <*> v .:? "def"
        <*> v .:? "dam"
        <*> v .:? "str"
        <*> v .:? "range"
        <*> v .:? "load" .!= 0
        <*> v .:? "cost" .!= "N/A"
instance ToJSON Weapon where
    toJSON x = objectOmittingNull . catMaybes $
        [ pairIf (weaponName x /= "") "name" (weaponName x)
        , pairIf (weaponAbility x /= "") "ability" (weaponAbility x)
        , pairIf (weaponInit x /= 0) "init" (weaponInit x)
        , Just ("atk" .= atk x)
        , Just ("def" .= def x)
        , Just ("dam" .= dam x)
        , Just ("str" .= str x)
        , Just ("range" .= range x)
        , pairIf (load x /= 0) "load" (load x)
        , pairIf (weaponCost x /= "N/A") "cost" (weaponCost x)
        ]
instance FromJSON Armour where
    parseJSON = withObject "Armour" $ \v -> Armour
        <$> v .:? "name" .!= ""
        <*> v .:? "load" .!= 0
        <*> v .:? "protection" .!= 0
        <*> v .:? "cost" .!= "N/A"
instance ToJSON Armour where
    toJSON x = objectOmittingNull . catMaybes $
        [ pairIf (armourName x /= "") "name" (armourName x)
        , pairIf (armourLoad x /= 0) "load" (armourLoad x)
        , pairIf (armourProtection x /= 0) "protection" (armourProtection x)
        , pairIf (armourCost x /= "N/A") "cost" (armourCost x)
        ]

