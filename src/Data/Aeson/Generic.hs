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
module Data.Aeson.Generic (readObject) where

import qualified Data.Aeson as A
import qualified Data.Yaml as Y
import qualified Data.ByteString.Lazy as LB

import Control.Exception ( try, SomeException )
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
