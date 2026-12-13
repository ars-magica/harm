{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Main
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Test suite runner for harm.
--
-- The test cases live in the "Test" modules, grouped by the module
-- they test; the golden file tests are in "Golden".  This module only
-- runs them:
--
--  * "Test.GameRules"  -- XP and score arithmetic
--  * "Test.Calendar"    -- narrative time (seasons and years)
--  * "Test.HList"       -- hierarchical text output
--  * "Test.Data"        -- the data support modules
--  * "Test.DB"          -- the database loader and book references
--  * "Test.RoundTrip"   -- YAML serialisation of the data model
--  * "Test.Aging"       -- the aging table and age bookkeeping
--  * "Golden"           -- golden file tests for the full pipeline
--
-- The suite is run with @cabal test@.
--
-----------------------------------------------------------------------------
module Main (main) where

import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import Golden ( goldenTests )
import Test.Aging ( agingTests )
import Test.Finances ( financeTests )
import Test.Calendar ( calendarTests )
import Test.Data ( dataTests )
import Test.DB ( dbTests, dbPropertyTests )
import Test.GameRules ( gameRulesTests )
import Test.HList ( hlistTests )
import Test.RoundTrip ( roundTripTests )
import Test.StoryObject ( storyObjectTests )
import Test.Covenant ( covenantTests )

runTest :: (String, Property) -> IO Bool
runTest (name, p) = do
    putStrLn ("== " ++ name)
    r <- quickCheckWithResult stdArgs { maxSuccess = 200 } p
    case r of
        Success{} -> return True
        _         -> putStrLn ("FAILED: " ++ name) >> return False

-- | Run one IO test, e.g. a golden file test.
runIOTest :: (String, IO Bool) -> IO Bool
runIOTest (name, a) = do
    putStrLn ("== " ++ name)
    ok <- a
    if ok then return True else putStrLn ("FAILED: " ++ name) >> return False

main :: IO ()
main = do
    oks <- mapM runTest
        (concat [ gameRulesTests, calendarTests, hlistTests
                , dataTests, dbPropertyTests, agingTests
                , financeTests, storyObjectTests, covenantTests ])
    dbs <- mapM runIOTest dbTests
    rts <- mapM runIOTest roundTripTests
    goks <- mapM runIOTest goldenTests
    let allOks = oks ++ dbs ++ rts ++ goks
    if and allOks
        then putStrLn ("All " ++ show (length allOks) ++ " tests passed.") >> exitSuccess
        else putStrLn (show (length (filter not allOks)) ++ " tests FAILED.") >> exitFailure
