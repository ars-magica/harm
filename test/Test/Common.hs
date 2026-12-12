-----------------------------------------------------------------------------
-- |
-- Module      :  Test.Common
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Generators shared by the test modules.
--
-----------------------------------------------------------------------------
module Test.Common ( genString ) where

import Test.QuickCheck

-- | Strings built from characters that are safe in JSON and YAML.
genString :: Gen String
genString = listOf $ elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ " .-")
