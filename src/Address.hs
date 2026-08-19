module Address
  ( Address
  ) where

import Data.Word

-- | 32-bit ARM address space (ARM7-family).
type Address = Word32
