-- | Encoders for a useful subset of ARM and Thumb opcodes (used by tests
-- and the built-in demos).
module Encode
  ( armAluImm
  , armAluReg
  , armAluRegShift
  , armBranch
  , armBx
  , armBlxReg
  , armClz
  , armMul
  , armMla
  , armLdrStrImm
  , armLdrhStrhImm
  , armLdmStm
  , armMrs
  , armMsrReg
  , armSwi
  , armSwp
  , thumbMovImm
  , thumbAddImm
  , thumbSubImm
  , thumbCmpImm
  , thumbAddReg
  , thumbAlu
  , thumbLslImm
  , thumbB
  , thumbBCond
  , thumbBx
  , thumbHiMov
  , thumbHiAdd
  , thumbLdrPc
  , thumbLdrStrImm
  , thumbPush
  , thumbPop
  , thumbSwi
  , thumbBl
  , a64Movz
  , a64Movk
  , a64Movn
  , a64AddImm
  , a64SubImm
  , a64SubsImm
  , a64AddReg
  , a64SubReg
  , a64OrrReg
  , a64B
  , a64Bl
  , a64BCond
  , a64Ret
  , a64Br
  , a64Blr
  , a64Svc
  , a64LdrOff
  , a64StrOff
  , a64Mul
  , a64Cbz
  , wordsToBytes
  , halfsToBytes
  ) where

import Data.Bits
import Data.Word

import Types

armAluImm :: Condition -> AluOp -> Bool -> Int -> Int -> Word32 -> Word32
armAluImm cond op s rn rd imm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. bit 25
  .|. (opcodeFromAlu op `shiftL` 21)
  .|. (if s then bit 20 else 0)
  .|. (fromIntegral rn `shiftL` 16)
  .|. (fromIntegral rd `shiftL` 12)
  .|. (imm .&. 0xFF)

armAluReg :: Condition -> AluOp -> Bool -> Int -> Int -> Int -> Word32
armAluReg cond op s rn rd rm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. (opcodeFromAlu op `shiftL` 21)
  .|. (if s then bit 20 else 0)
  .|. (fromIntegral rn `shiftL` 16)
  .|. (fromIntegral rd `shiftL` 12)
  .|. fromIntegral rm

armAluRegShift :: Condition -> AluOp -> Bool -> Int -> Int -> Int -> ShiftKind -> Word8 -> Word32
armAluRegShift cond op s rn rd rm sh amt =
  armAluReg cond op s rn rd rm
    .|. (fromIntegral amt `shiftL` 7)
    .|. (shiftCode sh `shiftL` 5)

shiftCode :: ShiftKind -> Word32
shiftCode LSL = 0
shiftCode LSR = 1
shiftCode ASR = 2
shiftCode ROR = 3
shiftCode RRX = 3

armBranch :: Condition -> Bool -> Int -> Word32
armBranch cond link off =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x0A000000
  .|. (if link then bit 24 else 0)
  .|. (fromIntegral off .&. 0x00FFFFFF)

armBx :: Condition -> Int -> Word32
armBx cond rm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x012FFF10
  .|. fromIntegral rm

armBlxReg :: Condition -> Int -> Word32
armBlxReg cond rm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x012FFF30
  .|. fromIntegral rm

armClz :: Condition -> Int -> Int -> Word32
armClz cond rd rm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x016F0F10
  .|. (fromIntegral rd `shiftL` 12)
  .|. fromIntegral rm

armMul :: Condition -> Bool -> Int -> Int -> Int -> Word32
armMul cond s rd rm rs =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x00000090
  .|. (if s then bit 20 else 0)
  .|. (fromIntegral rd `shiftL` 16)
  .|. (fromIntegral rs `shiftL` 8)
  .|. fromIntegral rm

armMla :: Condition -> Bool -> Int -> Int -> Int -> Int -> Word32
armMla cond s rd rn rm rs =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x00200090
  .|. (if s then bit 20 else 0)
  .|. (fromIntegral rd `shiftL` 16)
  .|. (fromIntegral rn `shiftL` 12)
  .|. (fromIntegral rs `shiftL` 8)
  .|. fromIntegral rm

armLdrStrImm :: Condition -> Bool -> Bool -> Bool -> Bool -> Bool -> Int -> Int -> Word32 -> Word32
armLdrStrImm cond load pre up byte wb rn rd imm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x04000000
  .|. (if pre  then bit 24 else 0)
  .|. (if up   then bit 23 else 0)
  .|. (if byte then bit 22 else 0)
  .|. (if wb   then bit 21 else 0)
  .|. (if load then bit 20 else 0)
  .|. (fromIntegral rn `shiftL` 16)
  .|. (fromIntegral rd `shiftL` 12)
  .|. (imm .&. 0xFFF)

armLdrhStrhImm :: Condition -> Bool -> Bool -> Bool -> Int -> Int -> Word32 -> Word32
armLdrhStrhImm cond load pre up rn rd imm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x004000B0
  .|. (if pre  then bit 24 else 0)
  .|. (if up   then bit 23 else 0)
  .|. bit 22
  .|. (if load then bit 20 else 0)
  .|. (fromIntegral rn `shiftL` 16)
  .|. (fromIntegral rd `shiftL` 12)
  .|. ((imm .&. 0xF0) `shiftL` 4)
  .|. (imm .&. 0x0F)

armLdmStm :: Condition -> Bool -> Bool -> Bool -> Bool -> Bool -> Int -> Word16 -> Word32
armLdmStm cond p u s w l rn list =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x08000000
  .|. (if p then bit 24 else 0)
  .|. (if u then bit 23 else 0)
  .|. (if s then bit 22 else 0)
  .|. (if w then bit 21 else 0)
  .|. (if l then bit 20 else 0)
  .|. (fromIntegral rn `shiftL` 16)
  .|. fromIntegral list

armMrs :: Condition -> Bool -> Int -> Word32
armMrs cond spsr rd =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x010F0000
  .|. (if spsr then bit 22 else 0)
  .|. (fromIntegral rd `shiftL` 12)

armMsrReg :: Condition -> Bool -> Word8 -> Int -> Word32
armMsrReg cond spsr mask rm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x0120F000
  .|. (if spsr then bit 22 else 0)
  .|. (fromIntegral mask `shiftL` 16)
  .|. fromIntegral rm

armSwi :: Condition -> Word32 -> Word32
armSwi cond n =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x0F000000
  .|. (n .&. 0x00FFFFFF)

armSwp :: Condition -> Bool -> Int -> Int -> Int -> Word32
armSwp cond byte rd rn rm =
      (fromIntegral (fromEnum cond) `shiftL` 28)
  .|. 0x01000090
  .|. (if byte then bit 22 else 0)
  .|. (fromIntegral rn `shiftL` 16)
  .|. (fromIntegral rd `shiftL` 12)
  .|. fromIntegral rm

thumbMovImm :: Int -> Word32 -> Word16
thumbMovImm rd imm = 0x2000 .|. (fromIntegral rd `shiftL` 8) .|. fromIntegral (imm .&. 0xFF)

thumbAddImm :: Int -> Word32 -> Word16
thumbAddImm rd imm = 0x3000 .|. (fromIntegral rd `shiftL` 8) .|. fromIntegral (imm .&. 0xFF)

thumbSubImm :: Int -> Word32 -> Word16
thumbSubImm rd imm = 0x3800 .|. (fromIntegral rd `shiftL` 8) .|. fromIntegral (imm .&. 0xFF)

thumbCmpImm :: Int -> Word32 -> Word16
thumbCmpImm rd imm = 0x2800 .|. (fromIntegral rd `shiftL` 8) .|. fromIntegral (imm .&. 0xFF)

thumbAddReg :: Int -> Int -> Int -> Word16
thumbAddReg rd rs rn =
  0x1800 .|. (fromIntegral rn `shiftL` 6) .|. (fromIntegral rs `shiftL` 3) .|. fromIntegral rd

thumbAlu :: Word16 -> Int -> Int -> Word16
thumbAlu op rd rs =
  0x4000 .|. (op `shiftL` 6) .|. (fromIntegral rs `shiftL` 3) .|. fromIntegral rd

thumbLslImm :: Int -> Int -> Word8 -> Word16
thumbLslImm rd rs amt =
  fromIntegral amt `shiftL` 6 .|. fromIntegral rs `shiftL` 3 .|. fromIntegral rd

thumbB :: Int -> Word16
thumbB off = 0xE000 .|. (fromIntegral off .&. 0x7FF)

thumbBCond :: Condition -> Int -> Word16
thumbBCond cond off =
  0xD000 .|. (fromIntegral (fromEnum cond) `shiftL` 8) .|. (fromIntegral off .&. 0xFF)

thumbBx :: Int -> Word16
thumbBx rm =
  0x4700 .|. (fromIntegral rm `shiftL` 3)

thumbHiMov :: Int -> Int -> Word16
thumbHiMov rd rs =
  let h1 = if rd >= 8 then bit 7 else 0
      h2 = if rs >= 8 then bit 6 else 0
  in 0x4600 .|. h1 .|. h2
     .|. (fromIntegral (rs .&. 7) `shiftL` 3)
     .|. fromIntegral (rd .&. 7)

thumbHiAdd :: Int -> Int -> Word16
thumbHiAdd rd rs =
  let h1 = if rd >= 8 then bit 7 else 0
      h2 = if rs >= 8 then bit 6 else 0
  in 0x4400 .|. h1 .|. h2
     .|. (fromIntegral (rs .&. 7) `shiftL` 3)
     .|. fromIntegral (rd .&. 7)

thumbLdrPc :: Int -> Word32 -> Word16
thumbLdrPc rd imm =
  0x4800 .|. (fromIntegral rd `shiftL` 8) .|. fromIntegral ((imm `shiftR` 2) .&. 0xFF)

thumbLdrStrImm :: Bool -> Bool -> Int -> Int -> Word8 -> Word16
thumbLdrStrImm byte load rb rd offset5 =
      0x6000
  .|. (if byte then bit 12 else 0)
  .|. (if load then bit 11 else 0)
  .|. (fromIntegral offset5 `shiftL` 6)
  .|. (fromIntegral rb `shiftL` 3)
  .|. fromIntegral rd

thumbPush :: Bool -> Word8 -> Word16
thumbPush lr rlist =
  0xB400 .|. (if lr then bit 8 else 0) .|. fromIntegral rlist

thumbPop :: Bool -> Word8 -> Word16
thumbPop pc rlist =
  0xBC00 .|. (if pc then bit 8 else 0) .|. fromIntegral rlist

thumbSwi :: Word8 -> Word16
thumbSwi n = 0xDF00 .|. fromIntegral n

-- | Two-instruction Thumb BL.  @offBytes@ is the signed byte displacement
-- from the first instruction's PC+4 to the target.
thumbBl :: Int -> (Word16, Word16)
thumbBl offBytes =
  let off = offBytes `div` 2
      hi  = (off `shiftR` 11) .&. 0x7FF
      lo  = off .&. 0x7FF
  in (0xF000 .|. fromIntegral hi, 0xF800 .|. fromIntegral lo)

wordsToBytes :: [Word32] -> [Word8]
wordsToBytes = concatMap wordBytes

wordBytes :: Word32 -> [Word8]
wordBytes w =
  [ fromIntegral w
  , fromIntegral (w `shiftR` 8)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 24)
  ]

halfsToBytes :: [Word16] -> [Word8]
halfsToBytes = concatMap halfBytes

halfBytes :: Word16 -> [Word8]
halfBytes w = [fromIntegral w, fromIntegral (w `shiftR` 8)]

-- A64 --------------------------------------------------------------------

sfBit :: Bool -> Word32
sfBit True  = bit 31
sfBit False = 0

a64Movz :: Bool -> Int -> Int -> Word16 -> Word32
a64Movz sf rd hw imm =
  sfBit sf .|. 0x52800000
    .|. (fromIntegral hw .&. 3) `shiftL` 21
    .|. fromIntegral imm `shiftL` 5
    .|. fromIntegral rd

a64Movk :: Bool -> Int -> Int -> Word16 -> Word32
a64Movk sf rd hw imm =
  sfBit sf .|. 0x72800000
    .|. (fromIntegral hw .&. 3) `shiftL` 21
    .|. fromIntegral imm `shiftL` 5
    .|. fromIntegral rd

a64Movn :: Bool -> Int -> Int -> Word16 -> Word32
a64Movn sf rd hw imm =
  sfBit sf .|. 0x12800000
    .|. (fromIntegral hw .&. 3) `shiftL` 21
    .|. fromIntegral imm `shiftL` 5
    .|. fromIntegral rd

a64AddImm :: Bool -> Int -> Int -> Word32 -> Word32
a64AddImm sf rd rn imm =
  sfBit sf .|. 0x11000000
    .|. (imm .&. 0xFFF) `shiftL` 10
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

a64SubImm :: Bool -> Int -> Int -> Word32 -> Word32
a64SubImm sf rd rn imm =
  sfBit sf .|. 0x51000000
    .|. (imm .&. 0xFFF) `shiftL` 10
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

-- | SUBS (including CMP when rd = 31).
a64SubsImm :: Bool -> Int -> Int -> Word32 -> Word32
a64SubsImm sf rd rn imm =
  sfBit sf .|. 0x71000000
    .|. (imm .&. 0xFFF) `shiftL` 10
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

a64AddReg :: Bool -> Int -> Int -> Int -> Word32
a64AddReg sf rd rn rm =
  sfBit sf .|. 0x0B000000
    .|. fromIntegral rm `shiftL` 16
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

a64SubReg :: Bool -> Int -> Int -> Int -> Word32
a64SubReg sf rd rn rm =
  sfBit sf .|. 0x4B000000
    .|. fromIntegral rm `shiftL` 16
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

-- | ORR Xd, Xn, Xm.  MOV Xd, Xm is ORR Xd, XZR, Xm (rn = 31).
a64OrrReg :: Bool -> Int -> Int -> Int -> Word32
a64OrrReg sf rd rn rm =
  sfBit sf .|. 0x2A000000
    .|. fromIntegral rm `shiftL` 16
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

a64B :: Int -> Word32
a64B off = 0x14000000 .|. (fromIntegral off .&. 0x03FFFFFF)

a64Bl :: Int -> Word32
a64Bl off = 0x94000000 .|. (fromIntegral off .&. 0x03FFFFFF)

a64BCond :: Condition -> Int -> Word32
a64BCond cond off =
  0x54000000
    .|. (fromIntegral off .&. 0x7FFFF) `shiftL` 5
    .|. fromIntegral (fromEnum cond)

a64Ret :: Int -> Word32
a64Ret rn = 0xD65F0000 .|. fromIntegral rn `shiftL` 5

a64Br :: Int -> Word32
a64Br rn = 0xD61F0000 .|. fromIntegral rn `shiftL` 5

a64Blr :: Int -> Word32
a64Blr rn = 0xD63F0000 .|. fromIntegral rn `shiftL` 5

a64Svc :: Word16 -> Word32
a64Svc n = 0xD4000001 .|. fromIntegral n `shiftL` 5

-- | LDR/STR unsigned offset.  @scale@ is log2(size): 2 for W, 3 for X.
a64LdrOff :: Bool -> Int -> Int -> Word32 -> Word32
a64LdrOff sf rt rn imm =
  let size = if sf then 3 else 2 :: Word32
      scaled = imm `shiftR` fromIntegral size
  in (size `shiftL` 30) .|. 0x39400000
       .|. (scaled .&. 0xFFF) `shiftL` 10
       .|. fromIntegral rn `shiftL` 5
       .|. fromIntegral rt

a64StrOff :: Bool -> Int -> Int -> Word32 -> Word32
a64StrOff sf rt rn imm =
  let size = if sf then 3 else 2 :: Word32
      scaled = imm `shiftR` fromIntegral size
  in (size `shiftL` 30) .|. 0x39000000
       .|. (scaled .&. 0xFFF) `shiftL` 10
       .|. fromIntegral rn `shiftL` 5
       .|. fromIntegral rt

a64Mul :: Bool -> Int -> Int -> Int -> Word32
a64Mul sf rd rn rm =
  sfBit sf .|. 0x1B007C00
    .|. fromIntegral rm `shiftL` 16
    .|. fromIntegral rn `shiftL` 5
    .|. fromIntegral rd

a64Cbz :: Bool -> Bool -> Int -> Int -> Word32
a64Cbz sf nz rt off =
  sfBit sf .|. 0x34000000
    .|. (if nz then bit 24 else 0)
    .|. (fromIntegral off .&. 0x7FFFF) `shiftL` 5
    .|. fromIntegral rt
