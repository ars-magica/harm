{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Myst
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  MyST (Jupyter Book v2) configuration from the saga file.
--
-- The optional @myst@ key of the saga file allows configuration of the
-- 'myst.yml' project file which harm writes for Jupyter Book v2.
--
-- The @myst@ object supports two standard keys, both optional:
--
-- + @project@ is merged into the @project@ section of the generated
--   'myst.yml'.  Keys which harm generates itself (@id@, @title@,
--   @toc@) are used unless given here, so they can be overridden.
-- + @site@ is merged into the @site@ section, where @template@
--   defaults to @book-theme@ and @options.style@ to the style
--   sheet which harm writes for the book project.
--
-- Any other keys are copied to the top level of 'myst.yml'.
--
-- See <https://mystmd.org/guide/frontmatter> for the keys supported
-- by MyST MD.
--
-----------------------------------------------------------------------------
module ArM.Types.Myst ( MystConfig(..) ) where

import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import GHC.Generics

-- | MyST configuration from the @myst@ key of the saga file.
data MystConfig = MystConfig
    { mystProject :: Maybe Object
    -- ^ Entries merged into the @project@ section of 'myst.yml'.
    , mystSite :: Maybe Object
    -- ^ Entries merged into the @site@ section of 'myst.yml'.
    , mystOther :: Object
    -- ^ Other entries, written as top-level keys of 'myst.yml'.
    } deriving (Eq, Show, Generic)

instance FromJSON MystConfig where
    parseJSON = withObject "MystConfig" $ \v -> MystConfig
        <$> v .:? "project"
        <*> v .:? "site"
        <*> pure (KM.delete "site" (KM.delete "project" v))

instance ToJSON MystConfig where
    toJSON (MystConfig p s o) = Object (add "project" p (add "site" s o))
      where
        add _ Nothing  = id
        add k (Just v) = KM.insert k (Object v)
