{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  ArM.Types.Advancement.Validation
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  The `Validation` type for advancement reports.
--
-- A `Validation` is a message reporting an error, a warning, or a
-- successful test, attached to an advancement during processing.
--
-----------------------------------------------------------------------------
module ArM.Types.Advancement.Validation ( Validation(..) ) where

import Data.Aeson
import GHC.Generics

-- |
-- A Validation is a message reporting either an error or a successful test.
data Validation = ValidationError String
                | Validated String
                | ValidationWarning String
   deriving (Eq,Generic)

instance Show Validation where
    show (ValidationError x) = "ERROR: " ++ x
    show (Validated x) = "Validated: " ++ x
    show (ValidationWarning x) = "Warning: " ++ x

instance ToJSON Validation
instance FromJSON Validation
