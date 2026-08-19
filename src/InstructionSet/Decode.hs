-- | Top-level decode for ARM (Word32) and Thumb (Word16) encodings.
module InstructionSet.Decode
  ( Decode(..)
  , decodeARM
  , decodeThumb
  , decodeEncoded
  ) where

import Data.Word

import Instruction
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
