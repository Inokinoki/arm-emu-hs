-- | Thumb (T16) instruction decoder.  Encodings are lowered into the
-- same 'Instruction' IR used by the ARM decoder.
module InstructionSet.Thumb.Instruction
  ( decodeThumb
  , decodeMoveShiftedRegister
  , decodeAddSubstract
  , decodeMoveCompareAddSubstractImm
  , decodeALU
  , decodeHighRegisterOperationsAndBranchExchange
  , decodePCRelativeLoad
  , decodeLoadAndStore
  , decodeLoadAndStoreSignExtByteAndHalfword
  , decodeLoadAndStoreWithImmOffset
  , decodeLoadAndStoreHalfword
  , decodeSPRelativeLoadAndStore
  , decodeLoadAddress
  , decodeOffsetToSP
  , decodePushAndPopRegisters
  , decodeMultipleLoadAndStore
  , decodeConditionalBranch
  , decodeSoftwareIRQ
  , decodeUnconditionalBranch
  , decodeLongBranchWithLink
  ) where

import Data.Bits
import Data.Word

import Bits
import Instruction
import Types

decodeThumb :: Word16 -> Instruction
decodeThumb x
  | match 0xFF00 0xDF00 = decodeSoftwareIRQ x
  | match 0xF000 0xD000 = decodeConditionalBranch x
  | match 0xF800 0xE000 = decodeUnconditionalBranch x
  | match 0xF000 0xF000 = decodeLongBranchWithLink x
  | match 0xF600 0xB400 = decodePushAndPopRegisters x
  | match 0xFF00 0xB000 = decodeOffsetToSP x
  | match 0xF000 0xC000 = decodeMultipleLoadAndStore x
  | match 0xF000 0xA000 = decodeLoadAddress x
  | match 0xF000 0x9000 = decodeSPRelativeLoadAndStore x
  | match 0xF000 0x8000 = decodeLoadAndStoreHalfword x
  | match 0xE000 0x6000 = decodeLoadAndStoreWithImmOffset x
  | match 0xF200 0x5200 = decodeLoadAndStoreSignExtByteAndHalfword x
  | match 0xF200 0x5000 = decodeLoadAndStore x
  | match 0xF800 0x4800 = decodePCRelativeLoad x
  | match 0xFC00 0x4400 = decodeHighRegisterOperationsAndBranchExchange x
  | match 0xFC00 0x4000 = decodeALU x
  | match 0xE000 0x2000 = decodeMoveCompareAddSubstractImm x
  | match 0xF800 0x1800 = decodeAddSubstract x
  | match 0xE000 0x0000 = decodeMoveShiftedRegister x
  | otherwise = IUndefined (fromIntegral x)
  where
    match mask val = (x .&. mask) == val

reg3 :: Word16 -> Int -> Int
reg3 x lo = fromIntegral (bitField x (lo + 2) lo)

imm5 :: Word16 -> Word8
imm5 x = fromIntegral (bitField x 10 6)

imm8 :: Word16 -> Word32
imm8 x = fromIntegral (bitField x 7 0)

decodeMoveShiftedRegister :: Word16 -> Instruction
decodeMoveShiftedRegister x =
  let op = bitField x 12 11
      amt = imm5 x
      rs = reg3 x 3
      rd = reg3 x 0
      sh = case op of
             0 -> LSL
             1 -> LSR
             2 -> ASR
             _ -> LSL
  in IAlu AL_ MOV True 0 rd (OpRegImm rs sh amt)

decodeAddSubstract :: Word16 -> Instruction
decodeAddSubstract x =
  let opI = testBit x 10
      opS = testBit x 9
      rnO = fromIntegral (bitField x 8 6)
      rs  = reg3 x 3
      rd  = reg3 x 0
      alu = if opS then SUB else ADD
      op2 = if opI then OpImm (fromIntegral rnO) Nothing else OpRegImm rnO LSL 0
  in IAlu AL_ alu True rs rd op2

decodeMoveCompareAddSubstractImm :: Word16 -> Instruction
decodeMoveCompareAddSubstractImm x =
  let op = bitField x 12 11
      rd = fromIntegral (bitField x 10 8)
      imm = imm8 x
  in case op of
       0 -> IAlu AL_ MOV True 0 rd (OpImm imm Nothing)
       1 -> IAlu AL_ CMP True rd 0 (OpImm imm Nothing)
       2 -> IAlu AL_ ADD True rd rd (OpImm imm Nothing)
       _ -> IAlu AL_ SUB True rd rd (OpImm imm Nothing)

decodeALU :: Word16 -> Instruction
decodeALU x =
  let op = bitField x 9 6
      rs = reg3 x 3
      rd = reg3 x 0
  in case op of
       0x0 -> IAlu AL_ AND True rd rd (OpRegImm rs LSL 0)
       0x1 -> IAlu AL_ EOR True rd rd (OpRegImm rs LSL 0)
       0x2 -> IAlu AL_ MOV True 0 rd (OpRegReg rd LSL rs)
       0x3 -> IAlu AL_ MOV True 0 rd (OpRegReg rd LSR rs)
       0x4 -> IAlu AL_ MOV True 0 rd (OpRegReg rd ASR rs)
       0x5 -> IAlu AL_ ADC True rd rd (OpRegImm rs LSL 0)
       0x6 -> IAlu AL_ SBC True rd rd (OpRegImm rs LSL 0)
       0x7 -> IAlu AL_ MOV True 0 rd (OpRegReg rd ROR rs)
       0x8 -> IAlu AL_ TST True rd 0 (OpRegImm rs LSL 0)
       0x9 -> IAlu AL_ RSB True rs rd (OpImm 0 Nothing)
       0xA -> IAlu AL_ CMP True rd 0 (OpRegImm rs LSL 0)
       0xB -> IAlu AL_ CMN True rd 0 (OpRegImm rs LSL 0)
       0xC -> IAlu AL_ ORR True rd rd (OpRegImm rs LSL 0)
       0xD -> IMul AL_ False True rd 0 rs rd
       0xE -> IAlu AL_ BIC True rd rd (OpRegImm rs LSL 0)
       _   -> IAlu AL_ MVN True 0 rd (OpRegImm rs LSL 0)

decodeHighRegisterOperationsAndBranchExchange :: Word16 -> Instruction
decodeHighRegisterOperationsAndBranchExchange x =
  let op = bitField x 9 8
      h1 = testBit x 7
      h2 = testBit x 6
      rs = fromIntegral (bitField x 5 3) + if h2 then 8 else 0
      rd = fromIntegral (bitField x 2 0) + if h1 then 8 else 0
  in case op of
       0 -> IAlu AL_ ADD False rd rd (OpRegImm rs LSL 0)
       1 -> IAlu AL_ CMP True rd 0 (OpRegImm rs LSL 0)
       2 -> IAlu AL_ MOV False 0 rd (OpRegImm rs LSL 0)
       _ -> IBx AL_ rs

decodePCRelativeLoad :: Word16 -> Instruction
decodePCRelativeLoad x =
  let rd  = fromIntegral (bitField x 10 8)
      imm = imm8 x `shiftL` 2
  in IMem AL_ True SzWord PreIndex True False 15 rd (OpImm imm Nothing)

decodeLoadAndStore :: Word16 -> Instruction
decodeLoadAndStore x =
  let l  = testBit x 11
      b  = testBit x 10
      ro = reg3 x 6
      rb = reg3 x 3
      rd = reg3 x 0
      sz = if b then SzByte else SzWord
  in IMem AL_ l sz PreIndex True False rb rd (OpRegImm ro LSL 0)

decodeLoadAndStoreSignExtByteAndHalfword :: Word16 -> Instruction
decodeLoadAndStoreSignExtByteAndHalfword x =
  let h  = testBit x 11
      s  = testBit x 10
      ro = reg3 x 6
      rb = reg3 x 3
      rd = reg3 x 0
      (load, sz) = case (h, s) of
        (False, False) -> (False, SzHalf)
        (False, True)  -> (True,  SzSignedByte)
        (True,  False) -> (True,  SzHalf)
        (True,  True)  -> (True,  SzSignedHalf)
  in IMem AL_ load sz PreIndex True False rb rd (OpRegImm ro LSL 0)

decodeLoadAndStoreWithImmOffset :: Word16 -> Instruction
decodeLoadAndStoreWithImmOffset x =
  let b   = testBit x 12
      l   = testBit x 11
      off = fromIntegral (imm5 x) :: Word32
      rb  = reg3 x 3
      rd  = reg3 x 0
      imm = if b then off else off `shiftL` 2
      sz  = if b then SzByte else SzWord
  in IMem AL_ l sz PreIndex True False rb rd (OpImm imm Nothing)

decodeLoadAndStoreHalfword :: Word16 -> Instruction
decodeLoadAndStoreHalfword x =
  let l   = testBit x 11
      off = fromIntegral (imm5 x) `shiftL` 1
      rb  = reg3 x 3
      rd  = reg3 x 0
  in IMem AL_ l SzHalf PreIndex True False rb rd (OpImm off Nothing)

decodeSPRelativeLoadAndStore :: Word16 -> Instruction
decodeSPRelativeLoadAndStore x =
  let l   = testBit x 11
      rd  = fromIntegral (bitField x 10 8)
      imm = imm8 x `shiftL` 2
  in IMem AL_ l SzWord PreIndex True False 13 rd (OpImm imm Nothing)

decodeLoadAddress :: Word16 -> Instruction
decodeLoadAddress x =
  let sp  = testBit x 11
      rd  = fromIntegral (bitField x 10 8)
      imm = imm8 x `shiftL` 2
      rn  = if sp then 13 else 15
  in IAlu AL_ ADD False rn rd (OpImm imm Nothing)

decodeOffsetToSP :: Word16 -> Instruction
decodeOffsetToSP x =
  let sub = testBit x 7
      imm = fromIntegral (bitField x 6 0) `shiftL` 2
      op  = if sub then SUB else ADD
  in IAlu AL_ op False 13 13 (OpImm imm Nothing)

decodePushAndPopRegisters :: Word16 -> Instruction
decodePushAndPopRegisters x =
  let l     = testBit x 11
      rBit  = testBit x 8
      rlist = bitField x 7 0
      list  = rlist .|. (if rBit then (if l then bit 15 else bit 14) else 0)
  in if l
       then IBlock AL_ False True False True True  13 (fromIntegral list)
       else IBlock AL_ True  False False True False 13 (fromIntegral list)

decodeMultipleLoadAndStore :: Word16 -> Instruction
decodeMultipleLoadAndStore x =
  let l     = testBit x 11
      rb    = fromIntegral (bitField x 10 8)
      rlist = fromIntegral (bitField x 7 0)
  in IBlock AL_ False True False True l rb rlist

decodeConditionalBranch :: Word16 -> Instruction
decodeConditionalBranch x =
  let cond = decodeCondition (fromIntegral (bitField x 11 8))
      off  = signExtend 8 (bitField x 7 0)
  in IBranch cond False off

decodeSoftwareIRQ :: Word16 -> Instruction
decodeSoftwareIRQ x = ISwi AL_ (fromIntegral (bitField x 7 0))

decodeUnconditionalBranch :: Word16 -> Instruction
decodeUnconditionalBranch x =
  let off = signExtend 11 (bitField x 10 0)
  in IBranch AL_ False off

decodeLongBranchWithLink :: Word16 -> Instruction
decodeLongBranchWithLink x
  | not (testBit x 11) =
      IThumbBlHigh (signExtend 11 (bitField x 10 0))
  | otherwise =
      IThumbBlLow (fromIntegral (bitField x 10 0))
