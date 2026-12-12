-----------------------------------------------------------------------------
-- |
-- Module      :  Main
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Test suite for harm.
--
-- This suite tests the pure, foundational modules of harm:
--
--  * "ArM.GameRules"      -- XP and score arithmetic
--  * "ArM.Story.Calendar" -- narrative time (seasons and years)
--  * "Data.OList"         -- hierarchical text output
--  * "Data.HList"         -- hierarchical text output
--  * "Data.KeyPair"       -- generic key/value pairs with JSON instances
--
-- The suite is run with @cabal test@.
--
-----------------------------------------------------------------------------
module Main (main) where

import Data.Char (isHexDigit)
import Data.List (sortOn)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as Vector
import qualified Data.Yaml as Yaml
import System.Exit (exitFailure, exitSuccess)
import Test.QuickCheck

import ArM.GameRules
import ArM.Story.Calendar
import ArM.Types.Myst
import Data.Aeson.Yaml
import Data.HList
import Data.KeyPair
import Data.OList
import Data.UUID

import Golden ( goldenTests )

-- |
-- = Auxiliary functions

-- | Structural equality for 'OList', which has no 'Eq' instance.
eqO :: OList -> OList -> Bool
eqO (OString a) (OString b) = a == b
eqO (OList as)  (OList bs)  = length as == length bs && and (zipWith eqO as bs)
eqO _           _           = False

-- | Sort a 'KeyPairList' by key, so that lists decoded from JSON
-- (where key order is not preserved) can be compared.
sortKPL :: KeyPairList -> KeyPairList
sortKPL (KeyPairList ps) = KeyPairList (sortOn key ps)

-- | Strings built from characters that are safe in JSON and YAML.
genString :: Gen String
genString = listOf $ elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ " .-")

-- | All five seasons, including 'NoSeason'.
genSeason :: Gen Season
genSeason = elements [Spring, Summer, Autumn, Winter, NoSeason]

-- | A year range that is safe against integer overflow in the
-- season arithmetic.
genYear :: Gen Int
genYear = choose (-5000, 5000)

genHList :: Gen HList
genHList = sized gen
  where
    gen 0 = hlist <$> genString
    gen n = do
        s <- genString
        k <- choose (0, 2 :: Int)
        xs <- vectorOf k (gen (n `div` 3))
        return (HList s xs)

-- |
-- = ArM.GameRules

-- | The pyramid score is the sum of the numbers from 1 to n.
prop_pyramidScore :: Property
prop_pyramidScore = forAll (choose (0, 10000 :: Int)) $ \n ->
    pyramidScore n === (sum [1 .. n] :: Int)

-- | A score computed from n requires exactly pyramidScore n XP;
-- scoreFromXP and pyramidScore are mutually inverse.
prop_scoreFromXP_inverse :: Property
prop_scoreFromXP_inverse = forAll (choose (0, 1000 :: Int)) $ \n ->
    (scoreFromXP (pyramidScore n :: Int) :: Int) === n

-- | The XP total is split into a score and a remaining amount of XP,
-- which is non-negative and covers the score exactly five times over.
prop_getAbilityScore :: Property
prop_getAbilityScore = forAll (choose (0, 10 ^ (9 :: Int))) $ \x ->
    let (s, y) = getAbilityScore (Just x) :: (Int, Int)
    in  5 * pyramidScore s + y === x .&&. 0 <= y

-- | A missing XP total is treated as zero.
prop_getAbilityScore_nothing :: Bool
prop_getAbilityScore_nothing =
    getAbilityScore Nothing == (getAbilityScore (Just 0) :: (Int, Int))

-- |
-- = ArM.Story.Calendar

-- | seasonNext and seasonPrev are mutually inverse.
prop_season_roundtrip :: Property
prop_season_roundtrip = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    let t = SeasonTime s y
    in  seasonNext (seasonPrev t) === t .&&. seasonPrev (seasonNext t) === t

-- | Four seasons make one year.
prop_season_year :: Property
prop_season_year = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    s /= NoSeason ==>
        iterate seasonNext (SeasonTime s y) !! 4 === SeasonTime s (y + 1)
        .&&. iterate seasonPrev (SeasonTime s y) !! 4 === SeasonTime s (y - 1)

-- | Showing a season time and parsing it back gives the same time.
prop_show_parse_roundtrip :: Property
prop_show_parse_roundtrip = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    parseSeasonTime (Just (show (SeasonTime s y))) === SeasonTime s y

-- | Special season times are parsed from their documented spellings.
prop_parse_specials :: Bool
prop_parse_specials = and
    [ parseSeasonTime Nothing            == NoTime
    , parseSeasonTime (Just "GameStart") == GameStart
    , parseSeasonTime (Just "Game Start") == GameStart
    , parseSeasonTime (Just "Start")     == GameStart
    , parseSeasonTime (Just "NoTime")    == NoTime
    , parseSeasonTime (Just "N/A")       == NoTime
    , parseSeasonTime (Just (show GameStart)) == GameStart
    , parseSeasonTime (Just (show NoTime))    == NoTime
    ]

-- | Time moves forward under the Ord instance.
prop_season_order :: Property
prop_season_order = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    s /= NoSeason ==> SeasonTime s y < seasonNext (SeasonTime s y)

-- | The game season is the season following the last advancement,
-- except at game start.
prop_gameSeason :: Property
prop_gameSeason = forAll ((,) <$> genSeason <*> genYear) $ \(s, y) ->
    SeasonTime s y /= GameStart ==> gameSeason (SeasonTime s y) === seasonNext (SeasonTime s y)

prop_gameSeason_specials :: Bool
prop_gameSeason_specials =
    gameSeason GameStart == GameStart && gameSeason NoTime == NoTime

-- | showKey uses the game season, with fixed keys for special times.
prop_showKey :: Bool
prop_showKey = and
    [ showKey (SeasonTime Spring 1220) == "1220_Summer1220"
    , showKey (SeasonTime Autumn 1220) == "1220_Winter1220"
    , showKey (SeasonTime Winter 1220) == "1221_Spring1221"
    , showKey GameStart == "0010_GameStart"
    , showKey NoTime    == "9999_NoTime"
    ]

-- |
-- = Data.OList

prop_toOList :: [String] -> Bool
prop_toOList xs = eqO (toOList xs) (OList (map OString xs))

-- | foldOList flattens the first layer of a nested OList.
prop_foldOList :: [String] -> String -> Bool
prop_foldOList xs s =
    eqO (foldOList (OList [OList (map OString xs), OString s]))
        (OList (map OString (xs ++ [s])))

-- | indentOList renders an atomic item as a bullet.
prop_indentOString :: String -> Bool
prop_indentOString s = eqO (indentOList (OString s)) (OString ("+ " ++ s))

prop_isEmptyOList :: [String] -> Bool
prop_isEmptyOList xs = and
    [ isEmptyOList (OList [])
    , isEmptyOList (OString "")
    , not (any (isEmptyOList . OString) (filter (not . null) xs))
    , not (isEmptyOList (OList [OList []]))
    ]

-- | stringMD renders Nothing as an empty list and Just as a single line.
prop_stringMD :: Maybe String -> Bool
prop_stringMD ms = eqO (stringMD ms) (maybe (OList []) OString ms)

-- | nonemptyStringMD suppresses empty strings.
prop_nonemptyStringMD :: String -> Bool
prop_nonemptyStringMD s = eqO (nonemptyStringMD s) (if null s then OList [] else OString s)

-- | italicOString trims surrounding whitespace before italicising.
prop_italicOString :: Bool
prop_italicOString = and
    [ eqO (italicOString "  hello  ") (OString "*hello*")
    , eqO (italicOString "hello") (OString "*hello*")
    , eqO (italicOString "") (OString "**")
    ]

-- |
-- = Data.HList

-- | fromHList converts an HList header with children to a nested OList.
prop_fromHList :: Bool
prop_fromHList =
    eqO (fromHList (HList "a" [hlist "b"]))
        (OList [OString "a", OList [OString "b", OList []]])

-- | indentHList and indentOList . fromHList are equivalent, as
-- documented in Data.HList.
prop_indent_equivalence :: Property
prop_indent_equivalence = forAll genHList $ \h ->
    eqO (indentHList h) (indentOList (fromHList h))

-- | The empty HList renders as an empty OList, without a bullet.
prop_indentHList_empty :: Bool
prop_indentHList_empty = and
    [ eqO (indentHList (HList "" [])) (OList [])
    , eqO (indentHList (hlist "")) (OList []) ]

-- | pushTitle adds a new title above the old one.
prop_pushTitle :: Property
prop_pushTitle = forAll ((,) <$> genString <*> genHList) $ \(s, HList x xs) ->
    show (pushTitle s (HList x xs)) == show (HList s (HList x [] : xs))

-- | appendToHList appends children at the end of the subsidiary list.
prop_appendToHList :: Property
prop_appendToHList =
    forAll ((,) <$> listOf genHList <*> genHList) $ \(ys, HList s xs) ->
        show (appendToHList ys (HList s xs)) == show (HList s (xs ++ ys))

-- | maybeHList gives Nothing for an empty string.
prop_maybeHList :: String -> Bool
prop_maybeHList s =
    show (maybeHList s) == show (if null s then Nothing else Just (HList s []))

prop_isEmptyHList :: Bool
prop_isEmptyHList = and
    [ isEmptyHList (HList "" [])
    , not (isEmptyHList (HList "x" []))
    , not (isEmptyHList (HList "" [hlist "x"]))
    ]

-- |
-- = Data.KeyPair

genFieldValue :: Gen FieldValue
genFieldValue = oneof
    [ IntValue <$> arbitrary
    , TextValue . T.pack <$> genString
    ]

-- | KeyPairList survives a JSON round trip, modulo key order.
prop_keypair_roundtrip :: Property
prop_keypair_roundtrip = forAll genPairs $ \kvs ->
    let kpl = KeyPairList (map (uncurry KeyPair) kvs)
        enc = Aeson.encode kpl
    in  (sortKPL <$> Aeson.decode enc) === Just (sortKPL kpl)
  where
    genPairs = do
        n <- choose (0, 8 :: Int)
        mapM (\i -> (,) ("key" ++ show i) <$> genFieldValue) [1 .. n]

-- | Object values, such as booleans and null, also round trip.
prop_keypair_objectvalues :: Bool
prop_keypair_objectvalues =
    (sortKPL <$> Aeson.decode enc) == Just (sortKPL kpl)
  where
    kpl = KeyPairList
        [ KeyPair "flag" (ObjectValue (Aeson.Bool True))
        , KeyPair "nil"  (ObjectValue Aeson.Null)
        ]
    enc = Aeson.encode kpl

-- | Key pairs print as label, tab, value, newline.
prop_keypair_show :: Bool
prop_keypair_show = show (KeyPair "label" (IntValue 5)) == "label:\t5\n"

-- |
-- = Data.UUID

-- | The name UUID has the standard 8-4-4-4-12 format, with version 5
-- and a valid variant nibble.
prop_uuid_format :: String -> Bool
prop_uuid_format s = and
    [ length u == 36
    , map (u !!) [8, 13, 18, 23] == "----"
    , u !! 14 == '5'
    , u !! 19 `elem` ("89ab" :: String)
    , all isHexDigit (filter (/= '-') u)
    ]
  where u = uuidFromName s

-- | Distinct names give distinct UUIDs.
prop_uuid_injective :: Property
prop_uuid_injective =
    forAll ((,) <$> genString <*> genString) $ \(a, b) ->
        a == b || uuidFromName a /= uuidFromName b

-- |
-- = Data.Aeson.Yaml

-- | A generator for aeson values, limited to strings that are safe
-- in YAML and JSON.
genScalarValue :: Gen Aeson.Value
genScalarValue = oneof
    [ Aeson.String . T.pack <$> genString
    , Aeson.Bool <$> arbitrary
    , Aeson.Number . fromIntegral <$> (arbitrary :: Gen Int)
    , pure Aeson.Null ]

genValue :: Gen Aeson.Value
genValue = sized $ \n ->
    if n <= 1 then genScalarValue else frequency
        [ (3, genScalarValue)
        , (2, Aeson.Array . Vector.fromList
                <$> listOf (resize (n `div` 3) genValue))
        , (2, Aeson.Object . KM.fromList
                <$> listOf (resize (n `div` 3) genEntry))
        ]

-- | One key/value pair for a generated object.
genEntry :: Gen (Key.Key, Aeson.Value)
genEntry = do
    k <- genString
    v <- genValue
    return (Key.fromString k, v)

-- | Parse a YAML document and compare it with the expected value.
yamlParsesTo :: String -> Aeson.Value -> Bool
yamlParsesTo doc expect =
    either (const Nothing) Just
        (Yaml.decodeEither' (TE.encodeUtf8 (T.pack doc)))
    == Just expect

-- | The emitted YAML parses back to the same value.
prop_yaml_roundtrip :: Property
prop_yaml_roundtrip = forAll genValue $ \v ->
    emitYaml [("root", fromValue v)] `yamlParsesTo`
        Aeson.Object (KM.fromList [(Key.fromString "root", v)])

-- | Strings which need escaping survive the round trip.
prop_yaml_escapes :: Bool
prop_yaml_escapes = all roundtrip
    [ "a\"b", "back\\slash", "line\nbreak", "tab\there"
    , "123", "true", "null", "", "- dash", "colon: space" ]
  where
    roundtrip s = emitYaml [("x", YString s)] `yamlParsesTo`
        Aeson.Object (KM.fromList [(Key.fromString "x", Aeson.String (T.pack s))])

-- |
-- = ArM.Types.Myst

-- | The myst section is split into project, site, and other entries.
prop_myst_parse :: Bool
prop_myst_parse = case Aeson.decode sampleDoc of
    Just (MystConfig (Just p) (Just s) o) -> and
        [ KM.member (Key.fromString "id") p
        , KM.member (Key.fromString "template") s
        , KM.member (Key.fromString "exports") o
        , not (KM.member (Key.fromString "project") o)
        , not (KM.member (Key.fromString "site") o) ]
    _ -> False
  where
    sampleDoc = Aeson.encode $ Aeson.Object $ KM.fromList
        [ kv "project" $ Aeson.Object $ KM.fromList
            [ kv "id" (str "uuid"), kv "keywords" (str "test") ]
        , kv "site" $ Aeson.Object $ KM.fromList
            [ kv "template" (str "book-theme") ]
        , kv "exports" (Aeson.Array Vector.empty) ]
    kv k v = (Key.fromString k, v)
    str = Aeson.String . T.pack

-- |
-- = Test runner

tests :: [(String, Property)]
tests =
    [ ("ArM.GameRules: pyramidScore is the sum 1..n", property prop_pyramidScore)
    , ("ArM.GameRules: scoreFromXP is inverse of pyramidScore", property prop_scoreFromXP_inverse)
    , ("ArM.GameRules: getAbilityScore splits XP into score and remainder", property prop_getAbilityScore)
    , ("ArM.GameRules: getAbilityScore Nothing equals zero XP", property prop_getAbilityScore_nothing)
    , ("ArM.Story.Calendar: seasonNext and seasonPrev are inverse", property prop_season_roundtrip)
    , ("ArM.Story.Calendar: four seasons make one year", property prop_season_year)
    , ("ArM.Story.Calendar: show and parse round trip", property prop_show_parse_roundtrip)
    , ("ArM.Story.Calendar: special times are parsed", property prop_parse_specials)
    , ("ArM.Story.Calendar: time moves forward", property prop_season_order)
    , ("ArM.Story.Calendar: gameSeason is the next season", property prop_gameSeason)
    , ("ArM.Story.Calendar: gameSeason at special times", property prop_gameSeason_specials)
    , ("ArM.Story.Calendar: showKey uses the game season", property prop_showKey)
    , ("Data.OList: toOList", property prop_toOList)
    , ("Data.OList: foldOList flattens one layer", property prop_foldOList)
    , ("Data.OList: indentOList renders bullets", property prop_indentOString)
    , ("Data.OList: isEmptyOList", property prop_isEmptyOList)
    , ("Data.OList: stringMD", property prop_stringMD)
    , ("Data.OList: nonemptyStringMD", property prop_nonemptyStringMD)
    , ("Data.OList: italicOString trims whitespace", property prop_italicOString)
    , ("Data.HList: fromHList", property prop_fromHList)
    , ("Data.HList: indentHList equals indentOList . fromHList", property prop_indent_equivalence)
    , ("Data.HList: indentHList on the empty HList", property prop_indentHList_empty)
    , ("Data.HList: pushTitle", property prop_pushTitle)
    , ("Data.HList: appendToHList", property prop_appendToHList)
    , ("Data.HList: maybeHList", property prop_maybeHList)
    , ("Data.HList: isEmptyHList", property prop_isEmptyHList)
    , ("Data.KeyPair: JSON round trip", property prop_keypair_roundtrip)
    , ("Data.KeyPair: object values round trip", property prop_keypair_objectvalues)
    , ("Data.KeyPair: show format", property prop_keypair_show)
    , ("Data.UUID: name UUID format", property prop_uuid_format)
    , ("Data.UUID: distinct names give distinct UUIDs", property prop_uuid_injective)
    , ("Data.Aeson.Yaml: emitted YAML parses back", property prop_yaml_roundtrip)
    , ("Data.Aeson.Yaml: strings are escaped", property prop_yaml_escapes)
    , ("ArM.Types.Myst: parsing the myst section", property prop_myst_parse)
    ]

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
    oks <- mapM runTest tests
    goks <- mapM runIOTest goldenTests
    let allOks = oks ++ goks
    if and allOks
        then putStrLn ("All " ++ show (length allOks) ++ " tests passed.") >> exitSuccess
        else putStrLn (show (length (filter not allOks)) ++ " tests FAILED.") >> exitFailure
