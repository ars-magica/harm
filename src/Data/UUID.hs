-----------------------------------------------------------------------------
-- |
-- Module      :  Data.UUID
-- Copyright   :  (c) Hans Georg Schaathun <hg+gamer@schaathun.net>
-- License     :  see LICENSE
--
-- Maintainer  :  hg+gamer@schaathun.net
--
-- Description :  Deterministic name-based UUIDs.
--
-- MyST project files ('myst.yml') use a UUID to identify the project.
-- This module provides a deterministic, name-based UUID, so that the
-- 'myst.yml' file generated for a saga always gets the same id.
--
-- The UUID is not a cryptographic hash; it is built from two FNV-1a
-- hashes of the name (see 'uuidFromName') and formatted as a version 5
-- (name-based) UUID.
--
-----------------------------------------------------------------------------
module Data.UUID ( uuidFromName ) where

import Data.Bits
import qualified Data.ByteString as BS
import Data.Char ( intToDigit )
import qualified Data.Text as T
import Data.Text.Encoding ( encodeUtf8 )
import Data.Word

-- | The FNV-1a offset basis for 64-bit hashes.
fnvOffset :: Word64
fnvOffset = 0xcbf29ce484222325

-- | The FNV-1a prime for 64-bit hashes.
fnvPrime :: Word64
fnvPrime = 0x100000001b3

-- | The FNV-1a hash of a byte string, from a given seed.
fnv1a :: Word64 -> BS.ByteString -> Word64
fnv1a = BS.foldl' step
  where step h b = (h `xor` fromIntegral b) * fnvPrime

-- | A deterministic UUID for the given name.
--
-- The same name always gives the same UUID, and different names are
-- unlikely to give the same UUID.  The result has the format of a
-- version 5 (name-based) UUID, but it is not a standard hash.
uuidFromName :: String -> String
uuidFromName s = format h1 h2
  where
    w  = encodeUtf8 (T.pack s)
    h1 = fnv1a fnvOffset w
    h2 = fnv1a (h1 `xor` 0x9e3779b97f4a7c15) w

-- | Format two 64-bit hashes as a version 5 UUID.
-- The version nibble is set to 5 and the variant nibble to 10 (a).
format :: Word64 -> Word64 -> String
format a b = concat
    [ chunk 0 8, "-", chunk 8 4, "-", '5' : chunk 13 3
    , "-", 'a' : chunk 17 3, "-", chunk 20 12 ]
  where
    hex = toHex a ++ toHex b
    chunk i n = take n (drop i hex)

-- | Render a 64-bit word as 16 lowercase hexadecimal digits.
toHex :: Word64 -> String
toHex w = [ intToDigit (fromIntegral ((w `shiftR` (4 * k)) .&. 0xf))
          | k <- [15, 14 .. 0] ]
