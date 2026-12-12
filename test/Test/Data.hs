-----------------------------------------------------------------------------
-- |
-- Module      :  Test.Data
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Tests for the data support modules.
--
-- This module tests "Data.KeyPair", "Data.UUID", "Data.Aeson.Yaml",
-- "Data.Aeson.YamlPos", the slug function of "Data.Aeson.Generic",
-- and the myst configuration type "ArM.Types.Myst".
--
-----------------------------------------------------------------------------
module Test.Data ( dataTests ) where

import Data.Char (isHexDigit)
import Data.List (sortOn)
import Test.QuickCheck

import ArM.Types.Myst
import Data.Aeson.Generic ( slug )
import Data.Aeson.Yaml
import Data.Aeson.YamlPos
import Data.KeyPair
import Data.UUID
import Test.Common ( genString )

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as Vector
import qualified Data.Yaml as Yaml

-- |
-- = Data.KeyPair

-- | Sort a 'KeyPairList' by key, so that lists decoded from JSON
-- (where key order is not preserved) can be compared.
sortKPL :: KeyPairList -> KeyPairList
sortKPL (KeyPairList ps) = KeyPairList (sortOn key ps)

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

dataTests :: [(String, Property)]
dataTests =
    [ ("Data.KeyPair: JSON round trip", property prop_keypair_roundtrip)
    , ("Data.KeyPair: object values round trip", property prop_keypair_objectvalues)
    , ("Data.KeyPair: show format", property prop_keypair_show)
    , ("Data.UUID: name UUID format", property prop_uuid_format)
    , ("Data.UUID: distinct names give distinct UUIDs", property prop_uuid_injective)
    , ("Data.Aeson.Yaml: emitted YAML parses back", property prop_yaml_roundtrip)
    , ("Data.Aeson.Yaml: strings are escaped", property prop_yaml_escapes)
    , ("Data.Aeson.Generic: slug makes keys from names", property prop_slug)
    , ("ArM.Types.Myst: parsing the myst section", property prop_myst_parse)
    , ("Data.Aeson.YamlPos: aeson error paths are parsed", property prop_yamlpos_parseAesonPath)
    , ("Data.Aeson.YamlPos: paths render back in aeson format", property prop_yamlpos_showSegs)
    , ("Data.Aeson.YamlPos: failing field is extracted", property prop_yamlpos_aesonField)
    , ("Data.Aeson.YamlPos: paths resolve to source lines", property prop_yamlpos_pathLine)
    , ("Data.Aeson.YamlPos: same-indent sequences resolve", property prop_yamlpos_sameIndentSeq)
    , ("Data.Aeson.YamlPos: quoted and block scalars are skipped", property prop_yamlpos_skipScalars)
    , ("Data.Aeson.YamlPos: missing paths give Nothing", property prop_yamlpos_missingPath)
    ]
