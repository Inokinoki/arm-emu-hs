-- | Top-level decode for ARM (Word32), Thumb (Word16), and A64 (Word32).
module InstructionSet.Decode
  ( Decode(..)
  , decodeARM
  , decodeThumb
  , decodeA64
  , decodeEncoded
  ) where

import Data.Word

import Instruction
import InstructionSet.A64.Instruction (decodeA64)
import InstructionSet.ARM.Instruction (decodeARM)
import InstructionSet.Thumb.Instruction (decodeThumb)

class Decode a where
  decodeWord :: a -> Instruction

instance Decode Word32 where
  decodeWord = decodeARM

instance Decode Word16 where
  decodeWord = decodeThumb

decodeEncoded :: Encoded -> Instruction
decodeEncoded (EncodedARM w)   = decodeARM w
decodeEncoded (EncodedThumb w) = decodeThumb w
decodeEncoded (EncodedA64 w)   = IA64 (decodeA64 w)
