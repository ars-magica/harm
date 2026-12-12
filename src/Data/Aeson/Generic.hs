----------------------------------------------------------------------------- -- |
-- Module      :  Data.Aeson.Generic
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  
--    Generic file reader for JSON and YAML.
--
-- This module exploits the fact that the Yaml module reuses the
-- ToJSON/FromJSON instances from Aeson to process Yaml files.
-- The `readObject` function checks the file extension and uses
-- the decoder from the appropriate library to parse either YAML
-- or JSON.
--
-- All parse errors are reported on one line with the file name and,
-- where possible, the line number of the offending text:
--
-- + YAML syntax errors give the line and column reported by libyaml.
-- + Aeson 'FromJSON' errors give the line number found by resolving
--   the aeson error path in the source text; see "Data.Aeson.YamlPos".
-- + JSON errors give the aeson error path, as JSON files carry no
--   line information.
--
-----------------------------------------------------------------------------
module Data.Aeson.Generic ( readObject
                          , readKeyedObjects
                          , slug
                          , freeKey
                          ) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Yaml as Y
import qualified Data.ByteString.Lazy as LB

import Control.Exception ( try, SomeException )
import Data.Char ( isAlphaNum, toLower )
import Data.Foldable ( toList )
import Data.List ( intercalate )
import System.FilePath (splitExtension)

import ArM.Debug.Trace

import Data.Aeson.YamlPos

-- | Read and parse an object from a JSON or YAML file.
-- The filename has to end in .yaml or .yml for YAML and .json for JSON.
--
-- If the file cannot be parsed, an error message identifying the
-- file and the position of the error is printed, and 'Nothing' is
-- returned.
readObject :: A.FromJSON t => String -> IO (Maybe t)
readObject fn = trace fn $ readObject' $ typedFile fn

-- | Read and parse an object from a JSON or YAML file.
-- This is a helper for `readObject`
readObject' :: A.FromJSON t => TypedFileName -> IO (Maybe t)
readObject' (YAML fn) =  Y.decodeFileEither fn >>= ydecode fn
readObject' (JSON fn) = LB.readFile fn >>= jdecode fn
readObject' (UnknownType fn) = putStrLn ("ERROR [readObject] Unknown file extension: " ++ fn) 
                             >> return Nothing

ydecode :: A.FromJSON t => String ->  Either Y.ParseException t -> IO (Maybe t)
ydecode fn (Left x) = yamlError fn x >>= putStrLn >> return Nothing
ydecode _ (Right x) =  return $ Just x

jdecode :: A.FromJSON t => String -> LB.ByteString -> IO (Maybe t)
jdecode fn bs = case A.eitherDecode bs of
    Left msg -> putStrLn ("ERROR [readObject] " ++ fn ++ ": " ++ msg)
              >> return Nothing
    Right x  -> return $ Just x

-- | Format a YAML parse error with the file name and, where possible,
-- the position of the offending text.
yamlError :: String -> Y.ParseException -> IO String
yamlError fn (Y.AesonException msg) = do
    ml <- aesonLine fn msg
    let loc = case ml of
            Just l  -> fn ++ ":" ++ show l ++ ": "
            Nothing -> fn ++ ": "
    return $ "ERROR [readObject] " ++ loc ++ msg
yamlError fn (Y.InvalidYaml (Just (Y.YamlParseException prob _ pm)))
    = return $ "ERROR [readObject] " ++ fn ++ ":" ++ markLoc pm ++ prob
yamlError fn (Y.InvalidYaml (Just (Y.YamlException msg)))
    = return $ "ERROR [readObject] " ++ fn ++ ": " ++ msg
yamlError fn x = return $ "ERROR [readObject] " ++ fn ++ ": " ++ show x

-- | Format the 0-based line and column of a YAML mark as a
-- @line:column: @ position for an error message.
markLoc :: Y.YamlMark -> String
markLoc m = show (Y.yamlLine m + 1) ++ ":" ++ show (Y.yamlColumn m + 1) ++ ": "

-- | Resolve the line number of an aeson 'FromJSON' error in a YAML
-- file, by resolving the aeson error path in the source text.
aesonLine :: String -> String -> IO (Maybe Int)
aesonLine fn msg = do
    r <- try (readFile fn) :: IO (Either SomeException String)
    return $ case r of
        Left _   -> Nothing
        Right t  -> errorLine t msg

-- | Find the line of an aeson error in the YAML source text: the
-- line of the value at the error path, of the key of the offending
-- field, or of the enclosing object, in that order of preference.
errorLine :: String -> String -> Maybe Int
errorLine t msg = do
    (segs, _) <- parseAesonPath msg
    let parent = if null segs then [] else init segs
    case yamlPathLine t segs of
        Just l  -> Just l
        Nothing -> case aesonField msg of
            Just k  -> case yamlFieldLine t parent k of
                Just l  -> Just l
                Nothing -> yamlPathLine t parent
            Nothing -> yamlPathLine t parent

-- | Typed filename to distinguish YAML and JSON files. 
data TypedFileName = YAML String | JSON String | UnknownType String

-- | Check file extension
typedFile :: String -> TypedFileName
typedFile fn | getExtension fn == ".yaml" = YAML fn
             | getExtension fn == ".yml" = YAML fn
             | getExtension fn == ".json" = JSON fn
             | otherwise = UnknownType fn


-- | Get the file extension from a filename
getExtension :: String  -- ^ Filename
             -> String  -- ^ File extension
getExtension = snd . splitExtension


-- |
-- == Keyed objects
--
-- Database files hold a list of objects, each keyed by one of its
-- fields.  The 'readKeyedObjects' function reads such a file and
-- assigns each record a key: the key field if it is present and not
-- empty, or else a key generated from the name of the object.

-- | Make a database key from a name: lower case letters and digits
-- with dashes between the words.
slug :: String -> String
slug = intercalate "-" . words . map clean
  where clean c | isAlphaNum c = toLower c
                | otherwise = ' '

-- | The first key of the form @k@, @k-2@, @k-3@, ... which is not in
-- the given list of keys already in use.
freeKey :: [ String ]  -- ^ keys already in use
        -> String      -- ^ the wanted key
        -> String
freeKey used k | k `notElem` used = k
               | otherwise = head
                  [ k' | n <- [ 2 :: Int .. ]
                       , let k' = k ++ "-" ++ show n
                       , k' `notElem` used ]

-- | Read a list of objects from a YAML or JSON file, assigning each
-- object a key: the value of the key field if it is present and not
-- empty, or else a key generated from the name returned by the
-- second argument.  Generated keys are unique among the keys of the
-- file, and they are written into the key field of the returned
-- object, so that the decoded object carries the generated key.
--
-- Records that have neither a key field nor a name to generate a key
-- from give an error message with the file and line.
readKeyedObjects :: A.FromJSON t
                 => String          -- ^ name of the key field
                 -> (t -> String)   -- ^ name to generate a key from
                 -> String          -- ^ file name
                 -> IO [ (String, A.Object, Bool) ]
                 -- ^ (key, object with the key written into the key
                 -- field, and whether the key was generated)
readKeyedObjects keyField namefn fn = do
    mt <- readObject fn
    ts <- maybe (error dberr) return mt
    mv <- readRawValues fn
    vs <- maybe (error dberr) return mv
    txt <- fileText fn
    go txt [] (zip3 [ 0 :: Int .. ] vs ts)
  where
    dberr = "Failed to read database file: " ++ fn
    go _ _ [] = return []
    go txt used ((i, v, t):rest) = do
        (k, o, g) <- keyRecord keyField namefn fn txt (i, v, t)
        let kf = freeKey used k
            (k', o') = if g then (kf, KM.insert key (A.String $ T.pack kf) o)
                            else (k, o)
        rest' <- go txt (k':used) rest
        return ((k', o', g):rest')
    key = K.fromString keyField

-- | Assign a key to one record: the key field if it is present and
-- not empty, otherwise the base key generated from the object's
-- name.  The generated key is not written into the object; the
-- caller does that once it has been made unique.
keyRecord :: String          -- ^ name of the key field
          -> (t -> String)   -- ^ name to generate a key from
          -> String          -- ^ file name
          -> Maybe String    -- ^ file text, for error positions
          -> (Int, A.Value, t)
          -> IO (String, A.Object, Bool)
keyRecord keyField namefn fn txt (i, A.Object o, t) =
    case KM.lookup (K.fromString keyField) o of
        Just (A.String s) | not (T.null s) -> return (T.unpack s, o, False)
        _ | not (null nm) -> return (slug nm, o, True)
          | otherwise -> do
              putStrLn ("ERROR [readKeyedObjects] " ++ recordLoc fn txt i
                  ++ "record " ++ show (i + 1) ++ " has neither a '"
                  ++ keyField ++ "' key nor a name to generate a key from")
              error "missing database key"
  where nm = namefn t
keyRecord _ _ fn _ (i, _, _) = do
    putStrLn ("ERROR [readKeyedObjects] " ++ fn ++ ": record "
                ++ show (i + 1) ++ " is not an object")
    error "malformed database record"

-- | A file position for an error message: the line of the record if
-- the file text is available, otherwise just the file name.
recordLoc :: String        -- ^ file name
          -> Maybe String  -- ^ file text, for line positions
          -> Int           -- ^ 0-based record number
          -> String
recordLoc fn txt i = case txt of
    Just t  -> maybe (fn ++ ": ") (\l -> fn ++ ":" ++ show l ++ ": ")
                    (yamlPathLine t [Idx i])
    Nothing -> fn ++ ": "

-- | Read the raw values of a database file, without decoding them
-- at any particular type.
readRawValues :: String -> IO (Maybe [ A.Value ])
readRawValues fn = case typedFile fn of
    YAML f -> either (const Nothing) asList <$> Y.decodeFileEither f
    JSON f -> either (const Nothing) asList . A.eitherDecode <$> LB.readFile f
    UnknownType f -> putStrLn ("ERROR [readObject] Unknown file extension: " ++ f)
                     >> return Nothing
  where asList (A.Array xs) = Just (toList xs)
        asList _ = Nothing

-- | The text of a YAML file, for error positions.  JSON files carry
-- no line information, so Nothing is returned for them.
fileText :: String -> IO (Maybe String)
fileText fn = case typedFile fn of
    YAML f -> do r <- try (readFile f) :: IO (Either SomeException String)
                 return (either (const Nothing) Just r)
    _ -> return Nothing
