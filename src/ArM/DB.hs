{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.DB
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net>
--
-- Description :  Database types and the database loader.
--
-- A database is a 'Data.Map.Map' from a key to the objects of the
-- database.  Databases are read from YAML or JSON files, each holding
-- a list of objects; the key of an object is given by one of its
-- fields, e.g. @bookID@ or @spell@.
--
-- A database can be built from several files.  Objects occurring in
-- more than one file are merged field by field, before decoding:
--
-- + a field present in only one of the records is kept;
-- + equal field values are kept, so identical records are harmless;
-- + different values for the same field give an error message with
--   the file, line, record key, and field name;
-- + the free text list fields @narrative@, @comment@, and
--   @description@ are appended instead, earlier file first, unless
--   they are equal;
-- + records without a key get a key generated from their name, as
--   described in "Data.Aeson.Generic"; records with neither a key
--   nor a name give an error message.
--
-- The merge is done on the raw, undecoded objects, because decoding
-- cannot tell an absent field from one that holds its default value.
--
-----------------------------------------------------------------------------
module ArM.DB ( readDBs
              , spellLookup
              , findSpellRecord
              , SpellDB
              , WeaponDB
              , ArmourDB
              , BookDB
              ) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map as M
import qualified Data.Text as T

import Data.Aeson (FromJSON)
import Data.Aeson.Generic ( readKeyedObjects, freeKey )
import Data.Aeson.YamlPos
import Control.Monad ( foldM, mplus )

import ArM.Trait

type WeaponDB = M.Map String Weapon
type ArmourDB = M.Map String Armour

-- | A database of spell records, keyed by spell name.
type SpellDB = M.Map String SpellRecord

-- | A catalogue of books, keyed by book ID.
type BookDB = M.Map String Book

-- | A database of spell records, keyed by spell name.
spellLookup :: TraitKey -> SpellDB -> Maybe SpellRecord
spellLookup = M.lookup . spellKeyName

-- | The record for a spell: the spell's own record if it has one,
-- otherwise the shared record from the spell database.
findSpellRecord :: SpellDB -> Spell -> Maybe SpellRecord
findSpellRecord db s = spellTRecord s `mplus` spellLookup (traitKey s) db


-- | One record as loaded from a file, before decoding and merging.
data RawRecord = RawRecord
     { rrFile :: FilePath
     , rrText :: String        -- ^ file content, for error positions
     , rrIndex :: Int          -- ^ 0-based position of the record in the file
     , rrKey :: String
     , rrObject :: A.Object
     , rrGenerated :: Bool     -- ^ whether the key was generated from the name
     }

-- | A merge conflict: the later record conflicts with an earlier one
-- on the given field.
data MergeConflict = MergeConflict RawRecord FilePath K.Key

-- | The list fields which are appended rather than conflicting when
-- records with the same key are merged from different files.
appendFields :: [K.Key]
appendFields = [ "narrative", "comment", "description" ]


-- * The loader
-- | Load a database from one or more YAML or JSON files.
--
-- Each file holds a list of objects; every object is keyed in the
-- database by the given key field, or, when the key field is absent
-- or empty, by a key generated from the name returned by the second
-- argument; see "Data.Aeson.Generic" and 'readKeyedObjects'.
-- Objects with the same key from different files are merged; see
-- the module header for the policy.
readDBs :: forall t. FromJSON t
        => String        -- ^ name of the key field
        -> (t -> String) -- ^ name to generate a key from when the key field is absent
        -> [FilePath]    -- ^ database files
        -> IO (M.Map String t)
readDBs keyField namefn fns = do
    raws <- concat <$> mapM (readRawRecords @t keyField namefn) fns
    merged <- either reportConflict return
                  (foldM (insertRecord keyField) M.empty raws)
    decodeAll merged

-- | Read one file, returning its raw records with keys assigned by
-- 'readKeyedObjects'.
readRawRecords :: FromJSON t
               => String        -- ^ name of the key field
               -> (t -> String) -- ^ name to generate a key from
               -> FilePath
               -> IO [ RawRecord ]
readRawRecords keyField namefn fn = do
    rs <- readKeyedObjects keyField namefn fn
    text <- readFile fn
    return [ RawRecord fn text i k o g
           | (i, (k, o, g)) <- zip [ 0 :: Int .. ] rs ]

-- | Insert one raw record into the accumulating database of raw
-- objects, merging it with an earlier record with the same key.
--
-- A record with a generated key that cannot be merged with an
-- earlier record is given a fresh, unused key instead, as two
-- records that merely share a name are distinct objects.
insertRecord :: String
             -> M.Map String (A.Object, FilePath)
             -> RawRecord
             -> Either MergeConflict (M.Map String (A.Object, FilePath))
insertRecord keyField m rr = case M.lookup (rrKey rr) m of
    Nothing -> Right (M.insert (rrKey rr) (rrObject rr, rrFile rr) m)
    Just (old, oldFn)
      | rrGenerated rr, Left _ <- mergeObjects old (rrObject rr)
        -> insertRecord keyField m (bumpRecord keyField m rr)
      | otherwise -> case mergeObjects old (rrObject rr) of
            Left field -> Left (MergeConflict rr oldFn field)
            Right new  -> Right (M.insert (rrKey rr) (new, oldFn) m)

-- | Give a record with a generated key a fresh key that is unused in
-- the map, and write it into the raw object.
bumpRecord :: String
           -> M.Map String (A.Object, FilePath)
           -> RawRecord -> RawRecord
bumpRecord keyField m rr = rr
      { rrKey = k'
      , rrObject = KM.insert key (A.String $ T.pack k') (rrObject rr)
      }
  where k' = freeKey (M.keys m) (rrKey rr)
        key = K.fromString keyField

-- | Merge two raw objects field by field.
--
-- Fields only present in one of the objects are kept.  Fields present
-- in both must have equal values, except the append fields.  The name
-- of a conflicting field is returned.
mergeObjects :: A.Object -> A.Object -> Either K.Key A.Object
mergeObjects old new = foldM step old (KM.toList new)
  where
    step acc (k, v) = case KM.lookup k acc of
        Nothing -> Right (KM.insert k v acc)
        Just v'
          | v == v' -> Right acc
          | k `elem` appendFields
          , A.Array a <- v
          , A.Array b <- v' -> Right (KM.insert k (A.Array (b <> a)) acc)
          | otherwise -> Left k

-- | Print a merge conflict with the position of the offending field
-- in the later file, and stop.
reportConflict :: MergeConflict -> IO a
reportConflict (MergeConflict rr oldFn field) = do
    let ln = yamlFieldLine (rrText rr) [Idx (rrIndex rr)] (K.toString field)
        loc = case ln of
            Just l  -> rrFile rr ++ ":" ++ show l
            Nothing -> rrFile rr
    putStrLn ("ERROR [readDBs] " ++ loc ++ ": conflicting value for '"
                ++ K.toString field ++ "' in record \"" ++ rrKey rr
                ++ "\" (differs from " ++ oldFn ++ ")")
    error "conflicting records in database"

-- | Decode all merged objects into the target type.
decodeAll :: FromJSON t => M.Map String (A.Object, FilePath) -> IO (M.Map String t)
decodeAll = M.traverseWithKey dec
  where
    dec k (o, _) = case A.fromJSON (A.Object o) of
        A.Success x -> return x
        A.Error msg -> do
            putStrLn ("ERROR [readDBs] record \"" ++ k ++ "\": " ++ msg)
            error "failed to decode database record"
