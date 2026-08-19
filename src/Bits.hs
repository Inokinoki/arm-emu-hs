-- | Bit-field helpers used by the ARM/Thumb decoders and the barrel shifter.
module Bits
  ( bitField
  , bitN
  , signExtend
  , maskN
  ) where

import Data.Bits
import Data.Int (Int32)
import Data.Word

-- | Extract bits [@lo@ .. @hi@] (inclusive) from a word.
bitField :: (Bits a, Num a) => a -> Int -> Int -> a
bitField w hi lo = (w `shiftR` lo) .&. maskN (hi - lo + 1)

bitN :: (Bits a) => a -> Int -> Bool
bitN = testBit

-- | Sign-extend a @width@-bit value packed in the low bits of an integral.
signExtend :: Integral a => Int -> a -> Int32
signExtend width u =
  let w    = fromIntegral u :: Word32
      sign = testBit w (width - 1)
      ext  = complement (maskN width)
  in fromIntegral (if sign then w .|. ext else w .&. maskN width)

maskN :: (Bits a, Num a) => Int -> a
maskN n
  | n >= finiteBitSize (0 :: Word32) = complement 0
  | otherwise = (1 `shiftL` n) - 1
