{-# LANGUAGE StrictData #-}

-- | Byte-addressable little-endian memory backed by a sparse map.
module Memory
  ( Memory(..)
  , emptyMemory
  , read8
  , write8
  , read16
  , write16
  , read32
  , write32
  , read64
  , write64
  , loadBytes
  , loadWordsLE
  ) where

import Address
import Data.Bits
import Data.Word
import ExceptionTable
import qualified Data.Map.Strict as Map

data Memory = InstallMemory
  { exceptionTable :: ExceptionVector
  , ram            :: Map.Map Address Word8
  } deriving (Eq, Show)

emptyMemory :: Memory
emptyMemory = InstallMemory
  { exceptionTable = ExceptionVector 0 0 0 0 0 0 0
  , ram            = Map.empty
  }

read8 :: Memory -> Address -> Word8
read8 mem addr = Map.findWithDefault 0 addr (ram mem)

write8 :: Memory -> Address -> Word8 -> Memory
write8 mem addr b = mem { ram = Map.insert addr b (ram mem) }

read16 :: Memory -> Address -> Word16
read16 mem addr =
  let b0 = fromIntegral (read8 mem addr)
      b1 = fromIntegral (read8 mem (addr + 1))
  in b0 .|. (b1 `shiftL` 8)

write16 :: Memory -> Address -> Word16 -> Memory
write16 mem addr w =
  write8 (write8 mem addr (fromIntegral w))
         (addr + 1)
         (fromIntegral (w `shiftR` 8))

read32 :: Memory -> Address -> Word32
read32 mem addr =
  let b0 = fromIntegral (read8 mem addr)
      b1 = fromIntegral (read8 mem (addr + 1))
      b2 = fromIntegral (read8 mem (addr + 2))
      b3 = fromIntegral (read8 mem (addr + 3))
  in b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24)

write32 :: Memory -> Address -> Word32 -> Memory
write32 mem addr w =
  let m1 = write8 mem addr (fromIntegral w)
      m2 = write8 m1 (addr + 1) (fromIntegral (w `shiftR` 8))
      m3 = write8 m2 (addr + 2) (fromIntegral (w `shiftR` 16))
      m4 = write8 m3 (addr + 3) (fromIntegral (w `shiftR` 24))
  in m4

read64 :: Memory -> Address -> Word64
read64 mem addr =
  let lo = fromIntegral (read32 mem addr) :: Word64
      hi = fromIntegral (read32 mem (addr + 4)) :: Word64
  in lo .|. (hi `shiftL` 32)

write64 :: Memory -> Address -> Word64 -> Memory
write64 mem addr w =
  write32 (write32 mem addr (fromIntegral w))
          (addr + 4)
          (fromIntegral (w `shiftR` 32))

loadBytes :: Memory -> Address -> [Word8] -> Memory
loadBytes mem addr bytes =
  foldl (\m (i, b) -> write8 m (addr + fromIntegral i) b) mem (zip [0 :: Int ..] bytes)

loadWordsLE :: Memory -> Address -> [Word32] -> Memory
loadWordsLE mem addr ws =
  foldl (\m (i, w) -> write32 m (addr + fromIntegral i * 4) w) mem (zip [0 :: Int ..] ws)
