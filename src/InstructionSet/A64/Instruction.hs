-- | A64 (AArch64) instruction decoder for a practical integer subset.
module InstructionSet.A64.Instruction
  ( decodeA64
  ) where

import Data.Bits
import Data.Word

import A64.Instr
import Bits
import Types

decodeA64 :: Word32 -> A64Instr
decodeA64 w
  | bitField w 28 24 == 0x11 = decodeAddSubImm w
  | bitField w 28 23 == 0x25 = decodeMovWide w
  | bitField w 30 26 == 0x05 = decodeUncondBranch w
  | bitField w 31 24 == 0x54 = decodeBCond w
  | bitField w 30 25 == 0x1A = decodeCbz w
  | (w .&. 0xFFFFFC1F) == 0xD61F0000 = A64Br False (fromIntegral (bitField w 9 5))
  | (w .&. 0xFFFFFC1F) == 0xD63F0000 = A64Br True  (fromIntegral (bitField w 9 5))
  | (w .&. 0xFFFFFC1F) == 0xD65F0000 = A64Ret      (fromIntegral (bitField w 9 5))
  | (w .&. 0xFFE0001F) == 0xD4000001 = A64Svc (fromIntegral (bitField w 20 5))
  | w == 0xD503201F = A64Nop
  | bitField w 29 24 == 0x39 = decodeLdStUnsigned w
  | bitField w 28 24 == 0x0B && not (testBit w 21) = decodeAddSubShifted w
  | bitField w 28 24 == 0x0A && not (testBit w 21) = decodeLogicShifted w
  | bitField w 28 24 == 0x1B && not (testBit w 21) && not (testBit w 15) =
      decodeMadd w
  | (w .&. 0x7FE0F800) == 0x1AC02000 = decodeShiftVar w
  | otherwise = A64Udf w

sfBit :: Word32 -> Bool
sfBit w = testBit w 31

shiftKind2 :: Word32 -> ShiftKind
shiftKind2 0 = LSL
shiftKind2 1 = LSR
shiftKind2 2 = ASR
shiftKind2 _ = ROR

decodeAddSubImm :: Word32 -> A64Instr
decodeAddSubImm w =
  let sf  = sfBit w
      sub = testBit w 30
      s   = testBit w 29
      sh  = testBit w 22
      imm = bitField w 21 10
      rn  = fromIntegral (bitField w 9 5)
      rd  = fromIntegral (bitField w 4 0)
      val = if sh then fromIntegral imm `shiftL` 12 else fromIntegral imm
  in A64AddSub sf sub s True rn rd (A64OpImm val)

decodeAddSubShifted :: Word32 -> A64Instr
decodeAddSubShifted w =
  let sf  = sfBit w
      sub = testBit w 30
      s   = testBit w 29
      sh  = shiftKind2 (bitField w 23 22)
      rm  = fromIntegral (bitField w 20 16)
      amt = fromIntegral (bitField w 15 10)
      rn  = fromIntegral (bitField w 9 5)
      rd  = fromIntegral (bitField w 4 0)
  in A64AddSub sf sub s False rn rd (A64OpReg rm sh amt)

decodeMovWide :: Word32 -> A64Instr
decodeMovWide w =
  let sf  = sfBit w
      opc = bitField w 30 29
      hw  = fromIntegral (bitField w 22 21)
      imm = fromIntegral (bitField w 20 5)
      rd  = fromIntegral (bitField w 4 0)
      kind = case opc of
               0 -> Movn
               3 -> Movk
               _ -> Movz
  in A64MovWide kind sf rd hw imm

decodeUncondBranch :: Word32 -> A64Instr
decodeUncondBranch w =
  let link = testBit w 31
      off  = signExtend 26 (bitField w 25 0)
  in A64B link off

decodeBCond :: Word32 -> A64Instr
decodeBCond w
  | testBit w 4 = A64Udf w
  | otherwise =
      let cond = decodeCondition (bitField w 3 0)
          off  = signExtend 19 (bitField w 23 5)
      in A64BCond cond off

decodeCbz :: Word32 -> A64Instr
decodeCbz w =
  let sf  = sfBit w
      nz  = testBit w 24
      rt  = fromIntegral (bitField w 4 0)
      off = signExtend 19 (bitField w 23 5)
  in A64Cbz sf nz rt off

decodeLdStUnsigned :: Word32 -> A64Instr
decodeLdStUnsigned w =
  let size = bitField w 31 30
      opc  = bitField w 23 22
      imm  = bitField w 21 10
      rn   = fromIntegral (bitField w 9 5)
      rt   = fromIntegral (bitField w 4 0)
      (load, sz, scale) = case (size, opc) of
        (0, 0) -> (False, SzByte,  0)
        (0, 1) -> (True,  SzByte,  0)
        (1, 0) -> (False, SzHalf,  1)
        (1, 1) -> (True,  SzHalf,  1)
        (2, 0) -> (False, SzWord,  2)
        (2, 1) -> (True,  SzWord,  2)
        (3, 0) -> (False, SzDWord, 3)
        (3, 1) -> (True,  SzDWord, 3)
        _      -> (True,  SzDWord, 3)
      off = imm `shiftL` scale
  in A64LdSt load sz rn rt off

decodeLogicShifted :: Word32 -> A64Instr
decodeLogicShifted w =
  let sf  = sfBit w
      opc = bitField w 30 29
      n   = testBit w 21
      sh  = shiftKind2 (bitField w 23 22)
      rm  = fromIntegral (bitField w 20 16)
      amt = fromIntegral (bitField w 15 10)
      rn  = fromIntegral (bitField w 9 5)
      rd  = fromIntegral (bitField w 4 0)
      (op, s) = case (opc, n) of
        (0, False) -> (AND, False)
        (0, True)  -> (BIC, False)
        (1, _)     -> (ORR, False)
        (2, False) -> (EOR, False)
        (3, False) -> (AND, True)
        (3, True)  -> (BIC, True)
        _          -> (ORR, False)
  in A64Logic sf op s rn rd (A64OpReg rm sh amt)

decodeMadd :: Word32 -> A64Instr
decodeMadd w =
  let sf = sfBit w
      rd = fromIntegral (bitField w 4 0)
      rn = fromIntegral (bitField w 9 5)
      ra = fromIntegral (bitField w 14 10)
      rm = fromIntegral (bitField w 20 16)
  in A64Madd sf rd rn rm ra

decodeShiftVar :: Word32 -> A64Instr
decodeShiftVar w =
  let sf = sfBit w
      rd = fromIntegral (bitField w 4 0)
      rn = fromIntegral (bitField w 9 5)
      rm = fromIntegral (bitField w 20 16)
      op = bitField w 11 10
      sh = case op of
             0 -> LSL
             1 -> LSR
             2 -> ASR
             _ -> ROR
  in A64ShiftVar sf sh rd rn rm
