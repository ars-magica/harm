{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.DB
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net>
--
-- Description :  Database types
--
-- A database is a 'Data.Map.Map' from a key to the objects of the
-- database.  Databases are read from YAML or JSON files, each holding
-- a list of objects.
--
-----------------------------------------------------------------------------
module ArM.DB ( readDB
              , spellLookup
              , SpellDB
              , WeaponDB
              , ArmourDB
              ) where

import qualified Data.Map as M
import Data.Aeson (FromJSON)
import Data.Aeson.Generic (readObject)

import ArM.Trait

type WeaponDB = M.Map String Weapon
type ArmourDB = M.Map String Armour

-- | A database of spell records, keyed by spell name.
type SpellDB = M.Map String SpellRecord

-- | Load a database from a YAML or JSON file.  The file holds a list
-- of objects; each object is keyed in the database by the given key
-- function.
readDB :: FromJSON t
         => (t -> String)  -- ^ key function
         -> String        -- ^ filename
         -> IO (M.Map String t)
readDB key fn = do
    r <- readObject fn
    case r of
        Nothing -> error ("Failed to read database file: " ++ fn)
        Just xs -> return $ M.fromList [ (key x, x) | x <- xs ]

spellLookup :: TraitKey -> SpellDB -> Maybe SpellRecord
spellLookup = M.lookup . spellKeyName
