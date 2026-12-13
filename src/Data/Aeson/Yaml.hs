-----------------------------------------------------------------------------
-- |
-- Module      :  Data.Aeson.Yaml
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Emit aeson values as YAML text.
--
-- The `yaml` library can encode aeson values, but aeson objects do not
-- preserve key order, and the output is not readable for hand-editing.
-- This module provides a small emitter which renders an explicitly
-- ordered document in readable block style.
--
-- The 'YValue' type is an ordered counterpart of 'Data.Aeson.Value'.
-- The 'fromValue' conversion sorts object keys alphabetically, since
-- aeson provides no key order; generated documents should be built as
-- 'YMap' objects directly to control the order.
--
-----------------------------------------------------------------------------
module Data.Aeson.Yaml ( YValue(..)
                       , fromValue
                       , emitYaml
                       , emitYamlValue
                       ) where

import Data.Char ( intToDigit, isAlpha, isDigit, ord, toLower )
import Data.Foldable ( toList )
import Data.List ( sortOn )
import Data.Scientific ( Scientific, isInteger )
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T

-- | An ordered YAML value.
-- This mirrors 'Data.Aeson.Value', except that mappings keep an
-- explicit key order.
data YValue = YString String
            | YNumber Scientific
            | YBool Bool
            | YNull
            | YSeq [ YValue ]
            | YMap [ (String, YValue) ]

-- | Convert an aeson value to an ordered 'YValue'.
-- Object keys are sorted alphabetically, as aeson objects have no
-- key order.
fromValue :: A.Value -> YValue
fromValue (A.String t) = YString (T.unpack t)
fromValue (A.Number n) = YNumber n
fromValue (A.Bool b)   = YBool b
fromValue A.Null       = YNull
fromValue (A.Array a)  = YSeq (map fromValue (toList a))
fromValue (A.Object o) =
    YMap [ (K.toString k, fromValue v) | (k, v) <- sortOn fst (KM.toList o) ]

-- | Render a YAML document as a string.
-- The argument gives the top-level keys and values in order.
emitYaml :: [ (String, YValue) ] -> String
emitYaml = unlines . emitMap 0

-- | Render any YAML value as a document.  This is the general
-- counterpart of 'emitYaml', covering documents whose top level is
-- not a mapping, e.g. a sequence.
emitYamlValue :: YValue -> String
emitYamlValue (YMap xs) = emitYaml xs
emitYamlValue (YSeq xs) = unlines $ emitSeq 0 xs
emitYamlValue v = emitScalar v ++ "\n"

-- | Render a mapping at the given indentation level.
emitMap :: Int -> [ (String, YValue) ] -> [ String ]
emitMap _ [] = []
emitMap i ((k, v) : kvs) = kvLines ++ emitMap i kvs
  where
    ind = replicate i ' '
    qk = quoteKey k
    kvLines = case v of
        YMap [] -> [ ind ++ qk ++ ": {}" ]
        YSeq [] -> [ ind ++ qk ++ ": []" ]
        YMap xs -> (ind ++ qk ++ ":") : emitMap (i + 2) xs
        YSeq xs -> (ind ++ qk ++ ":") : emitSeq i xs
        _       -> [ ind ++ qk ++ ": " ++ emitScalar v ]

-- | Render a sequence at the given indentation level.
-- Sequence items are emitted at the same indentation as the mapping
-- key they belong to, which is standard block style YAML.
emitSeq :: Int -> [ YValue ] -> [ String ]
emitSeq _ [] = []
emitSeq i (v : vs) = emitItem i v ++ emitSeq i vs

-- | Render one sequence item.
emitItem :: Int -> YValue -> [ String ]
emitItem i (YMap []) = [ replicate i ' ' ++ "- {}" ]
emitItem i (YMap ((k, v) : rest)) = first : block ++ emitMap (i + 2) rest
  where
    ind = replicate i ' ' ++ "- "
    qk = quoteKey k
    (first, block) = case v of
        YMap [] -> (ind ++ qk ++ ": {}", [])
        YSeq [] -> (ind ++ qk ++ ": []", [])
        YMap xs -> (ind ++ qk ++ ":", emitMap (i + 4) xs)
        YSeq xs -> (ind ++ qk ++ ":", emitSeq (i + 4) xs)
        _       -> (ind ++ qk ++ ": " ++ emitScalar v, [])
emitItem i (YSeq []) = [ replicate i ' ' ++ "- []" ]
emitItem i (YSeq xs) = [replicate i ' ' ++ "-"] ++ emitSeq (i + 2) xs
emitItem i v = [ replicate i ' ' ++ "- " ++ emitScalar v ]

-- | Render a scalar value on a single line.
emitScalar :: YValue -> String
emitScalar (YString s) = quote s
emitScalar (YNumber n)
    | isInteger n = show (floor n :: Integer)
    | otherwise = show n
emitScalar (YBool True) = "true"
emitScalar (YBool False) = "false"
emitScalar YNull = "null"
emitScalar _ = error "emitScalar: not a scalar value"

-- | Render a mapping key, quoting only where required.
quoteKey :: String -> String
quoteKey k | plainKey k = k
           | otherwise = quote k

-- | True if the key can be emitted without quotes, that is, it is a
-- plain word which cannot be mistaken for another kind of value.
plainKey :: String -> Bool
plainKey [] = False
plainKey s@(c:cs) = isAlpha c
    && all ok cs
    && map toLower s `notElem` keywords
  where
    ok d = isAlpha d || isDigit d || d == '-' || d == '_'
    keywords = [ "true", "false", "null", "yes", "no", "on", "off" ]

-- | Render a string in YAML double-quoted style.
-- Keys as well as values are quoted, so that strings which look
-- like numbers or booleans, and empty strings, are not misparsed.
quote :: String -> String
quote s = '"' : concatMap f s ++ "\""
  where
    f '"' = "\\\""
    f '\\' = "\\\\"
    f '\n' = "\\n"
    f '\t' = "\\t"
    f '\r' = "\\r"
    f c | c < ' ' || c == '\DEL' = "\\x" ++ hex2 (ord c)
        | otherwise = [c]

-- | Two lowercase hexadecimal digits.
hex2 :: Int -> String
hex2 n = [ intToDigit ((n `div` 16) `mod` 16), intToDigit (n `mod` 16) ]
