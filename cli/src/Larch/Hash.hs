{- | A small non-cryptographic hash (FNV-1a, 64 bit) for cache directory names
and unit ids. Content integrity comes from git commit hashes, not this.
-}
module Larch.Hash (
    shortHash,
) where

import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word64)
import Numeric (showHex)

fnv1a :: String -> Word64
fnv1a = foldl' step 0xcbf29ce484222325
  where
    step h c = (h `xor` fromIntegral (ord c)) * 0x100000001b3

-- | 16 hex digits.
shortHash :: String -> String
shortHash s = let h = showHex (fnv1a s) "" in replicate (16 - length h) '0' ++ h
