{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Test.RoundTrip
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net>
--
-- Description :  Round trip tests for the YAML serialisation.
--
-- Every input file of the demo saga is decoded, written back to YAML
-- with 'ArM.IO.YAML.yamlString', and decoded again.  The value read
-- back must equal the value read from the file.
--
-- The output is not byte-identical to the input:  hand-written files
-- have their own key order, comments, and quoting, and the emitter
-- writes keys alphabetically.  The tests check that no data is lost
-- on the way through the data model, which is what matters for an
-- application that saves its state.
--
-----------------------------------------------------------------------------
module Test.RoundTrip ( roundTripTests ) where

import Data.Aeson ( FromJSON, ToJSON, Value(..), toJSON )
import Data.Aeson.Key ( fromString, toString )
import Data.Aeson.KeyMap ( keys, lookup )
import Data.Foldable ( toList )
import Data.List ( nub, sort )
import Data.Maybe ( fromMaybe, mapMaybe )
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Yaml as Y
import Prelude hiding ( lookup )

import ArM.IO.YAML ( yamlString )
import ArM.Trait ( Book, SpellRecord, Weapon, Armour )
import ArM.Types.Harm ( SagaFile, Character, Covenant )

-- | Round trip tests, one per input file of the demo saga.
roundTripTests :: [ (String, IO Bool) ]
roundTripTests =
    [ namedRT @SagaFile      "saga file" "Data/hibernia.yaml"
    , namedRT @Character     "character" "Data/cieran.yaml"
    , namedRT @Character     "character" "Data/eogan.yaml"
    , namedRT @Character     "character" "Data/tessa.yaml"
    , namedRT @Character     "character" "Data/hieronymus.yaml"
    , namedRT @Covenant      "covenant"  "Data/elksrun.yaml"
    , namedRT @[Book]        "books"     "Data/books.yaml"
    , namedRT @[SpellRecord] "spells"    "Data/spells.yaml"
    , namedRT @[Weapon]      "weapons"   "Data/weapons.yaml"
    , namedRT @[Armour]      "armour"    "Data/armour.yaml"
    ]

-- | One named test:  the file decodes, and the value read back from
-- its serialisation is equal to the value read from the file.
namedRT :: forall a. (FromJSON a, ToJSON a, Eq a)
        => String -> FilePath -> (String, IO Bool)
namedRT what fn = (what ++ " round trips " ++ fn, checkRoundTrip @a fn)

-- | Decode a file, serialise the value, decode again, and compare.
checkRoundTrip :: forall a. (FromJSON a, ToJSON a, Eq a)
               => FilePath -> IO Bool
checkRoundTrip fn = do
    mv <- decodeYamlFile @a fn
    case mv of
        Nothing -> return False
        Just v -> do
            mv2 <- decodeYamlText (yamlString v)
            case mv2 of
                Nothing -> do
                    putStrLn ("FAILED: " ++ fn
                              ++ ": the output does not parse")
                    return False
                Just v2
                    | v == v2 -> return True
                    | otherwise -> do
                        putStrLn ("FAILED: " ++ fn
                                  ++ ": the round trip differs at "
                                  ++ fromMaybe "(top level)"
                                      (firstDifference (toJSON v) (toJSON v2)))
                        return False

-- | Decode a YAML file, printing and reporting any parse error.
decodeYamlFile :: FromJSON a => FilePath -> IO (Maybe a)
decodeYamlFile fn = Y.decodeFileEither fn >>= report fn

-- | Decode a YAML string, reporting any parse error as being in the
-- generated output.
decodeYamlText :: FromJSON a => String -> IO (Maybe a)
decodeYamlText s = report "the output"
                 $ Y.decodeEither' (TE.encodeUtf8 (T.pack s))

report :: String -> Either Y.ParseException a -> IO (Maybe a)
report fn (Left e) = putStrLn ("FAILED: " ++ fn ++ ": " ++ show e)
                   >> return Nothing
report _ (Right v) = return (Just v)

-- | The path of the first difference between two aeson values, as a
-- diagnostic for a failed round trip.  Nothing if they are equal.
firstDifference :: Value -> Value -> Maybe String
firstDifference a b
    | a == b = Nothing
    | otherwise = Just (go "" a b)

go :: String -> Value -> Value -> String
go p (Object m1) (Object m2) =
    case mapMaybe keyDiff ks of
        (d:_) -> d
        [] -> p ++ ": objects differ"
    where ks = sort $ nub $ map toString (keys m1 ++ keys m2)
          keyDiff k = case (lookup (fromString k) m1, lookup (fromString k) m2) of
              (Just u, Just v) | u /= v -> Just (go (p ++ "/" ++ k) u v)
              (Nothing, Just _) -> Just (p ++ "/" ++ k ++ ": only in the file")
              (Just _, Nothing) -> Just (p ++ "/" ++ k ++ ": lost in the output")
              _ -> Nothing
go p (Array xs) (Array ys) =
    case mapMaybe itemDiff (zip3 [1 :: Int ..] (toList xs) (toList ys)) of
        (d:_) -> d
        [] -> p ++ ": lists of lengths "
              ++ show (length (toList xs), length (toList ys))
    where itemDiff (i, u, v) | u /= v = Just (go (p ++ "/" ++ show i) u v)
                              | otherwise = Nothing
go p u v = p ++ ": " ++ short (show u) ++ " /= " ++ short (show v)

-- | Abbreviate long values in diagnostics.
short :: String -> String
short s | length s > 80 = take 77 s ++ "..."
        | otherwise = s
