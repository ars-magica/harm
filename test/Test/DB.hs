{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Test.DB
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Tests for "ArM.DB" and book references in "ArM.Trait".
--
-----------------------------------------------------------------------------
module Test.DB ( dbTests, dbPropertyTests ) where

import Control.Exception ( try, evaluate, ErrorCall )
import Control.Monad ( zipWithM_ )
import Data.Aeson ( FromJSON(..), withObject, (.:?), (.!=) )
import Data.Maybe ( fromMaybe )
import System.Directory
import System.FilePath ( (</>) )
import Test.QuickCheck

import ArM.DB
import ArM.Trait

import qualified Data.Map as M

-- | A simple record type for testing the database loader.  The
-- records are keyed by the @id@ field; records without one get a key
-- generated from the @name@ field.
data TRec = TRec { trName :: Maybe String
                 , trLevel :: Maybe Int
                 , trComment :: [ String ]
                 }  deriving ( Eq, Show )
instance FromJSON TRec where
    parseJSON = withObject "TRec" $ \v -> TRec
        <$> v .:? "name"
        <*> v .:? "level"
        <*> v .:? "comment" .!= []

mkTRec :: String -> Maybe Int -> [ String ] -> TRec
mkTRec n l c = TRec (Just n) l c

-- | Write the given database files in a scratch directory and load
-- them with 'readDBs', catching any error.
runReadDBs :: [ (String, String) ]  -- ^ file contents, by basename
           -> IO (Either ErrorCall (M.Map String TRec))
runReadDBs files = do
    d <- getTemporaryDirectory
    let dir = d </> "harm-dbtest"
    removePathForcibly dir
    createDirectoryIfMissing True dir
    let fns = [ dir </> fn | (fn, _) <- files ]
    zipWithM_ (\(_, s) p -> writeFile p s) files fns
    try (readDBs "id" (fromMaybe "" . trName) fns >>= evaluate)

-- | Records from different files with the same key are merged:
-- absent fields are supplemented, identical records are kept once,
-- and comment lists are appended.
prop_readDBs_merge :: IO Bool
prop_readDBs_merge = do
    r <- runReadDBs
      [ ( "base.yaml", unlines
          [ "- id: \"A\"", "  name: \"AA\"", "  level: 5"
          , "- id: \"B\"", "  name: \"BB\"", "  level: 7" ] )
      , ( "supp.yaml", unlines
          [ "- id: \"A\"", "  comment: [\"x\"]"
          , "- id: \"B\"", "  name: \"BB\"", "  level: 7" ] )
      ]
    return $ case r of
        Right db -> M.lookup "A" db == Just (mkTRec "AA" (Just 5) [ "x" ])
                 && M.lookup "B" db == Just (mkTRec "BB" (Just 7) [])
        Left _   -> False

-- | The free text list fields are appended across files.
prop_readDBs_append :: IO Bool
prop_readDBs_append = do
    r <- runReadDBs
      [ ( "base.yaml", unlines
          [ "- id: \"A\"", "  name: \"AA\"", "  level: 5"
          , "  comment: [\"x\", \"y\"]" ] )
      , ( "supp.yaml", unlines
          [ "- id: \"A\"", "  comment: [\"y\", \"z\"]" ] )
      ]
    return $ case r of
        Right db -> M.lookup "A" db == Just (mkTRec "AA" (Just 5) [ "x", "y", "y", "z" ])
        Left _   -> False

-- | Inconsistent values for the same field give an error.
prop_readDBs_conflict :: IO Bool
prop_readDBs_conflict = do
    r <- runReadDBs
      [ ( "base.yaml", unlines [ "- id: \"A\"", "  name: \"AA\"", "  level: 5" ] )
      , ( "supp.yaml", unlines [ "- id: \"A\"", "  level: 6" ] )
      ]
    return $ case r of
        Left _  -> True
        Right _ -> False

-- | Records that have neither a key nor a name give an error.
prop_readDBs_nokey :: IO Bool
prop_readDBs_nokey = do
    r <- runReadDBs [ ( "base.yaml", unlines [ "- level: 5" ] ) ]
    return $ case r of
        Left _  -> True
        Right _ -> False

-- | Records without a key get one generated from their name.
prop_readDBs_genkey :: IO Bool
prop_readDBs_genkey = do
    r <- runReadDBs
      [ ( "base.yaml", unlines
          [ "- name: \"A Book\"", "  level: 5" ] ) ]
    return $ case r of
        Right db -> M.lookup "a-book" db == Just (mkTRec "A Book" (Just 5) [])
        Left _   -> False

-- | Generated keys are unique: two records with the same name but
-- different content get different keys.
prop_readDBs_genkey_unique :: IO Bool
prop_readDBs_genkey_unique = do
    r <- runReadDBs
      [ ( "base.yaml", unlines
          [ "- name: \"Same Name\"", "  level: 5"
          , "- name: \"Same Name\"", "  level: 7" ] ) ]
    return $ case r of
        Right db -> M.member "same-name" db && M.member "same-name-2" db
        Left _   -> False

-- | Books read from a covenant file get generated keys written into
-- the bookID field, keyed on the title.
prop_readBookFile_genkey :: IO Bool
prop_readBookFile_genkey = do
    d <- getTemporaryDirectory
    let dir = d </> "harm-booktest"
    removePathForcibly dir
    createDirectoryIfMissing True dir
    let fn = dir </> "books.yaml"
    writeFile fn (unlines
      [ "- title: \"A Book\"", "  count: 1"
      , "- bookID: \"x\"", "  title: \"X\"", "  count: 1"
      , "- title: \"A Book\"", "  count: 2" ])
    bs <- readBookFile fn
    return $ map bookID bs == [ "a-book", "x", "a-book-2" ]

-- | The book reference of a possession is resolved against the
-- catalogue; unknown keys are kept in place for the loader to
-- report at load time.
prop_resolveBookRef :: Bool
prop_resolveBookRef =
       case resolveBookRef db (ref "X") of
           p -> bookRef p == Nothing
             && map bookID (bookTexts p) == [ "X" ]
    && case resolveBookRef db (ref "Y") of
           p -> bookRef p == Just "Y"
             && null (bookTexts p)
  where
    db = M.fromList [ ( "X", defaultBook { bookID = "X", bookTitle = "T" } ) ]
    ref k = defaultPossession { bookRef = Just k }

dbTests :: [ (String, IO Bool) ]
dbTests =
    [ ("ArM.DB: records from several files are merged", prop_readDBs_merge)
    , ("ArM.DB: comment lists are appended", prop_readDBs_append)
    , ("ArM.DB: inconsistent values are an error", prop_readDBs_conflict)
    , ("ArM.DB: records without key or name are an error", prop_readDBs_nokey)
    , ("ArM.DB: keys are generated from names", prop_readDBs_genkey)
    , ("ArM.DB: generated keys are unique", prop_readDBs_genkey_unique)
    , ("ArM.Trait.Book: generated keys are written into books", prop_readBookFile_genkey)
    ]

dbPropertyTests :: [(String, Property)]
dbPropertyTests =
    [ ("ArM.Trait: book references are resolved", property prop_resolveBookRef)
    ]
