-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.IO.YAML
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
-- Maintainer  :  hg+gamer@schaathun.net>
--
-- Description :  Write data model objects back to YAML.
--
-- The data model objects read from the input files can be written
-- back to YAML in readable block style, so that the output can be
-- edited by hand and re-read.  This is the API for interactive
-- applications which hold a saga in memory and save it to file.
--
-- The output is deterministic, with object keys sorted
-- alphabetically.  It does not replicate the layout of the original
-- file; fields with no value are omitted.
--
-----------------------------------------------------------------------------
module ArM.IO.YAML (
          yamlString
         , writeYamlFile
       ) where

import Data.Aeson ( ToJSON, toJSON )
import Data.Aeson.Yaml ( emitYamlValue, fromValue )
import System.IO ( IOMode( WriteMode ), hPutStr, hSetNewlineMode
                 , noNewlineTranslation, withFile )

-- | Serialise a data model object to a YAML string in readable block
-- style, for hand editing and re-reading with 'ArM.IO.Read'.
yamlString :: ToJSON a => a -> String
yamlString = emitYamlValue . fromValue . toJSON

-- | Write a data model object to a YAML file, in readable block
-- style.  The file is written with LF newlines throughout.
writeYamlFile :: ToJSON a => FilePath -> a -> IO ()
writeYamlFile fn x = withFile fn WriteMode $ \h ->
    hSetNewlineMode h noNewlineTranslation >> hPutStr h (yamlString x)
