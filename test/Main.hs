{-# LANGUAGE OverloadedStrings #-}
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
--  * "Data.HList"         -- hierarchical text output
--  * "Data.KeyPair"       -- generic key/value pairs with JSON instances
--
-- The suite is run with @cabal test@.
--
-----------------------------------------------------------------------------
module Main (main) where

import Data.Char (isHexDigit)
import Data.List (sortOn)
import Control.Exception ( try, evaluate, ErrorCall )
import Control.Monad ( zipWithM_ )
import Data.Aeson ( withObject, (.:?), (.!=) )
import Data.Maybe ( fromMaybe )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as Vector
import qualified Data.Yaml as Yaml
import System.Directory
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ( (</>) )
import Test.QuickCheck

import ArM.DB
import ArM.GameRules
import ArM.Story.Calendar
import ArM.Trait
import ArM.Types.Myst
import Data.Aeson.Yaml
import Data.Aeson.YamlPos
import Data.Aeson.Generic ( slug )
import Data.HList
import Data.KeyPair
import Data.UUID

import Golden ( goldenTests )

-- |
-- = Auxiliary functions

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
-- = Data.HList

-- | fromHList flattens the tree depth first: the header line followed
-- by the lines of the subsidiaries in order.
prop_fromHList :: Bool
prop_fromHList = and
    [ fromHList (HList "" []) == []
    , fromHList (hlist "") == []
    , fromHList (hlist "a") == [ "a" ]
    , fromHList (HList "a" [ hlist "b", hlist "c" ]) == [ "a", "b", "c" ]
    , fromHList (HList "a" [ HList "b" [ hlist "c" ] ]) == [ "a", "b", "c" ]
    , fromHList (HList "a" [ HList "" [ hlist "b" ] ]) == [ "a", "", "b" ]
    , fromHList (HList "a" [ hlist "" ]) == [ "a", "" ]
    ]

-- | indentList renders every header as a bullet, indented one level
-- further per generation.  The reference implementation works on
-- lines rather than the tree, mirroring the historical rendering
-- through the retired OList type.
prop_indentList :: Property
prop_indentList = forAll genHList $ \h ->
    fromHList (indentList h) == indentRef "+ " h

indentRef :: String -> HList -> [ String ]
indentRef s (HList x ys) = (s ++ x) : concatMap (indentRef ("    " ++ s)) ys

-- | toHList drops leading empty strings; the first remaining string
-- becomes the header and the rest single-line subsidiaries.
prop_toHList :: [ String ] -> Bool
prop_toHList xs = toHList xs == case dropWhile null xs of
    []      -> HList "" []
    (y:ys)  -> HList y (map hlist ys)

-- | appendToHList appends children at the end of the subsidiary list.
prop_appendToHList :: Property
prop_appendToHList =
    forAll ((,) <$> listOf genHList <*> genHList) $ \(ys, HList s xs) ->
        appendToHList ys (HList s xs) == HList s (xs ++ ys)

-- | maybeHList gives Nothing for an empty string.
prop_maybeHList :: String -> Bool
prop_maybeHList s = maybeHList s == (if null s then Nothing else Just (HList s []))

prop_isEmptyHList :: Bool
prop_isEmptyHList = and
    [ isEmptyHList (HList "" [])
    , not (isEmptyHList (HList "x" []))
    , not (isEmptyHList (HList "" [ hlist "x" ]))
    ]

-- |
-- = Data.Aeson.Generic

-- | The slug turns a name into a lowercase key with dashes between
-- the words; other characters act as separators.
prop_slug :: Bool
prop_slug = and
    [ slug "The Calamity of Mann" == "the-calamity-of-mann"
    , slug "  Intrigue  Q9 " == "intrigue-q9"
    , slug "A'B!cd" == "a-b-cd"
    , slug "" == ""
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
            [ kv "id" (astr "uuid"), kv "keywords" (astr "test") ]
        , kv "site" $ Aeson.Object $ KM.fromList
            [ kv "template" (astr "book-theme") ]
        , kv "exports" (Aeson.Array Vector.empty) ]
    kv k v = (Key.fromString k, v)
    astr = Aeson.String . T.pack
-- |
-- = Data.Aeson.YamlPos

-- | YAML sample in the block style used by the harm data files,
-- exercising nested mappings, sequences at the same indentation as
-- their parent key, sequence items with a mapping starting on the
-- dash line, multi-line quoted scalars, and block scalars.
yamlPosSample :: String
yamlPosSample = unlines
    [ "title: Sample Saga"
    , "design:"
    , "- season: Spring 1220"
    , "  reads:"
    , "    book: RootHerbam"
    , "    quote: \"a multi-"
    , "      line quote\""
    , "  changes:"
    , "  - art: Mentem"
    , "    xp: 13"
    , "- season: Summer 1220"
    , "  note: >"
    , "    folded text"
    , "  answer: 42"
    ]

-- | The error path of an aeson message is parsed into segments.
prop_yamlpos_parseAesonPath :: Bool
prop_yamlpos_parseAesonPath =
    parseAesonPath "Error in $.design[1].answer: expected Number"
        == Just ( [Key "design", Idx 1, Key "answer"]
                 , "expected Number" )

-- | Parsed paths render back in the aeson format.
prop_yamlpos_showSegs :: Bool
prop_yamlpos_showSegs = case parseAesonPath msg of
    Just (segs, _) -> showSegs segs == "$.design[0].changes[1].xp"
    Nothing -> False
  where msg = "Error in $.design[0].changes[1].xp: bad value"

-- | The failing field can be extracted from aeson error messages.
prop_yamlpos_aesonField :: Bool
prop_yamlpos_aesonField =
       aesonField "key \"book\" not found" == Just "book"
    && aesonField "failed to parse field labtext: whatever" == Just "labtext"
    && aesonField "some other message" == Nothing

-- | Paths resolve to the line of the value in the source text.
prop_yamlpos_pathLine :: Bool
prop_yamlpos_pathLine =
       yamlPathLine yamlPosSample [Key "title"] == Just 1
    && yamlPathLine yamlPosSample [Key "design", Idx 0, Key "reads", Key "book"]
        == Just 5
    && yamlPathLine yamlPosSample [Key "design", Idx 1, Key "answer"]
        == Just 14

-- | Paths into sequences at the parent indentation and into mappings
-- starting on the dash line resolve correctly.
prop_yamlpos_sameIndentSeq :: Bool
prop_yamlpos_sameIndentSeq =
       yamlPathLine yamlPosSample [Key "design", Idx 0, Key "changes", Idx 0, Key "art"]
        == Just 9
    && yamlFieldLine yamlPosSample [Key "design", Idx 0, Key "changes", Idx 0] "xp"
        == Just 10

-- | Multi-line quoted scalars and block scalars are skipped.
prop_yamlpos_skipScalars :: Bool
prop_yamlpos_skipScalars =
       yamlPathLine yamlPosSample [Key "design", Idx 0, Key "changes"]
        == Just 9
    && yamlPathLine yamlPosSample [Key "design", Idx 1, Key "note"]
        == Just 12

-- | Paths that do not exist give Nothing, not a wrong line.
prop_yamlpos_missingPath :: Bool
prop_yamlpos_missingPath =
       yamlPathLine yamlPosSample [Key "nokey"] == Nothing
    && yamlPathLine yamlPosSample [Key "design", Idx 5] == Nothing
    && yamlFieldLine yamlPosSample [Key "design", Idx 0] "nokey" == Nothing

-- |
-- = ArM.DB

-- | A simple record type for testing the database loader.  The
-- records are keyed by the @id@ field; records without one get a key
-- generated from the @name@ field.
data TRec = TRec { trName :: Maybe String
                 , trLevel :: Maybe Int
                 , trComment :: [ String ]
                 }  deriving ( Eq, Show )
instance Aeson.FromJSON TRec where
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

-- |
-- = Test runner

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
    , ("Data.HList: fromHList flattens the tree", property prop_fromHList)
    , ("Data.HList: indentList renders bullets", property prop_indentList)
    , ("Data.HList: toHList drops leading empty strings", property prop_toHList)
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
    , ("Data.Aeson.YamlPos: aeson error paths are parsed", property prop_yamlpos_parseAesonPath)
    , ("Data.Aeson.Generic: slug makes keys from names", property prop_slug)
    , ("Data.Aeson.YamlPos: paths render back in aeson format", property prop_yamlpos_showSegs)
    , ("Data.Aeson.YamlPos: failing field is extracted", property prop_yamlpos_aesonField)
    , ("Data.Aeson.YamlPos: paths resolve to source lines", property prop_yamlpos_pathLine)
    , ("Data.Aeson.YamlPos: same-indent sequences resolve", property prop_yamlpos_sameIndentSeq)
    , ("Data.Aeson.YamlPos: quoted and block scalars are skipped", property prop_yamlpos_skipScalars)
    , ("Data.Aeson.YamlPos: missing paths give Nothing", property prop_yamlpos_missingPath)
    , ("ArM.Trait: book references are resolved", property prop_resolveBookRef)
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
    dbs <- mapM runIOTest dbTests
    let allOks = oks ++ dbs ++ goks
    if and allOks
        then putStrLn ("All " ++ show (length allOks) ++ " tests passed.") >> exitSuccess
        else putStrLn (show (length (filter not allOks)) ++ " tests FAILED.") >> exitFailure
