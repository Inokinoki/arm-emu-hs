-- | ARM (A32) instruction decoder for ARMv4T / ARMv5TE encodings.
module InstructionSet.ARM.Instruction
  ( decodeARM
  , decodeDataProcessing
  , decodeLoadStoreWithOffset
  , decodeLoadStoreMultiple
  , decodeLoadStoreMisc
  , decodeBranch
  , decodeBranchExchange
  , decodeMultiplyAccumulate
  , decodeMSRImmediate
  , decodeMSRRegister
  , decodeMRS
  ) where

import Data.Bits
import Data.Word

import Bits
import Instruction
import Types

decodeARM :: Word32 -> Instruction
decodeARM w
  | bitField w 31 28 == 0xF = decodeUnconditional w
  | otherwise =
      let cond = decodeCondition (bitField w 31 28)
      in case bitField w 27 25 of
           0x0 -> decodeGroup00 w cond
           0x1 -> decodeGroup001 w cond
           0x2 -> decodeLoadStoreImm w cond
           0x3 -> decodeLoadStoreReg w cond
           0x4 -> decodeLoadStoreMultiple w
           0x5 -> decodeBranch w
           0x7 | testBit w 24 -> ISwi cond (bitField w 23 0)
           _   -> IUndefined w

decodeUnconditional :: Word32 -> Instruction
decodeUnconditional w
  | bitField w 27 25 == 0x5 =
      IBlxImm (signExtend 24 (bitField w 23 0)) (testBit w 24)
  | otherwise = IUndefined w

decodeGroup00 :: Word32 -> Condition -> Instruction
decodeGroup00 w cond
  | bitField w 7 4 == 0x9 && bitField w 27 24 == 0 && not (testBit w 23) =
      decodeMultiplyAccumulate w
  | bitField w 7 4 == 0x9 && bitField w 27 23 == 0x1 =
      decodeMultiplyAccumulate w
  | bitField w 7 4 == 0x9 && bitField w 27 23 == 0x2 && bitField w 21 20 == 0 =
      decodeSwp w cond
  | testBit w 7 && testBit w 4 =
      decodeLoadStoreMisc w
  | bitField w 27 23 == 0x2 && not (testBit w 20) =
      decodeMisc w cond
  | otherwise =
      decodeDataProcessing w

decodeGroup001 :: Word32 -> Condition -> Instruction
decodeGroup001 w _cond
  | bitField w 27 23 == 0x6 && testBit w 21 && not (testBit w 20) =
      decodeMSRImmediate w
  | otherwise = decodeDataProcessing w

decodeSwp :: Word32 -> Condition -> Instruction
decodeSwp w cond =
  let byte = testBit w 22
      rn   = fromIntegral (bitField w 19 16)
      rd   = fromIntegral (bitField w 15 12)
      rm   = fromIntegral (bitField w 3 0)
  in ISwp cond byte rd rn rm

decodeMisc :: Word32 -> Condition -> Instruction
decodeMisc w cond
  | bitField w 27 20 == 0x12 && bitField w 7 4 == 0x1 =
      decodeBranchExchange w
  | bitField w 27 20 == 0x12 && bitField w 7 4 == 0x3 =
      IBlxReg cond (fromIntegral (bitField w 3 0))
  | bitField w 27 20 == 0x16 && bitField w 7 4 == 0x1 =
      IClz cond (fromIntegral (bitField w 15 12)) (fromIntegral (bitField w 3 0))
  | bitField w 27 23 == 0x2 && bitField w 21 20 == 0 && bitField w 7 4 == 0 =
      decodeMRS w
  | bitField w 27 23 == 0x2 && testBit w 21 && not (testBit w 20) =
      decodeMSRRegister w
  | otherwise = IUndefined w

decodeOperand2 :: Word32 -> Operand2
decodeOperand2 w
  | testBit w 25 =
      let rot  = fromIntegral (bitField w 11 8) :: Int
          imm8 = bitField w 7 0
          val  = imm8 `rotateR` (rot * 2)
          carry
            | rot == 0  = Nothing
            | otherwise = Just (testBit val 31)
      in OpImm val carry
  | testBit w 4 =
      let rs = fromIntegral (bitField w 11 8)
          sh = shiftKind (bitField w 6 5)
          rm = fromIntegral (bitField w 3 0)
      in OpRegReg rm sh rs
  | otherwise =
      let amt = fromIntegral (bitField w 11 7)
          sh  = shiftKind (bitField w 6 5)
          rm  = fromIntegral (bitField w 3 0)
      in OpRegImm rm sh amt

shiftKind :: Word32 -> ShiftKind
shiftKind 0 = LSL
shiftKind 1 = LSR
shiftKind 2 = ASR
shiftKind _ = ROR

decodeDataProcessing :: Word32 -> Instruction
decodeDataProcessing w =
  let cond = decodeCondition (bitField w 31 28)
      op   = aluFromOpcode (bitField w 24 21)
      s    = testBit w 20
      rn   = fromIntegral (bitField w 19 16)
      rd   = fromIntegral (bitField w 15 12)
      op2  = decodeOperand2 w
  in IAlu cond op s rn rd op2

decodeLoadStoreImm :: Word32 -> Condition -> Instruction
decodeLoadStoreImm w cond =
  let p    = testBit w 24
      u    = testBit w 23
      b    = testBit w 22
      ww   = testBit w 21
      l    = testBit w 20
      rn   = fromIntegral (bitField w 19 16)
      rd   = fromIntegral (bitField w 15 12)
      imm  = bitField w 11 0
      idx  = if p then PreIndex else PostIndex
      sz   = if b then SzByte else SzWord
  in IMem cond l sz idx u (ww || not p) rn rd (OpImm imm Nothing)

decodeLoadStoreReg :: Word32 -> Condition -> Instruction
decodeLoadStoreReg w cond
  | testBit w 4 = IUndefined w
  | otherwise =
      let p   = testBit w 24
          u   = testBit w 23
          b   = testBit w 22
          ww  = testBit w 21
          l   = testBit w 20
          rn  = fromIntegral (bitField w 19 16)
          rd  = fromIntegral (bitField w 15 12)
          amt = fromIntegral (bitField w 11 7)
          sh  = shiftKind (bitField w 6 5)
          rm  = fromIntegral (bitField w 3 0)
          idx = if p then PreIndex else PostIndex
          sz  = if b then SzByte else SzWord
      in IMem cond l sz idx u (ww || not p) rn rd (OpRegImm rm sh amt)

decodeLoadStoreWithOffset :: Word32 -> Instruction
decodeLoadStoreWithOffset w =
  let cond = decodeCondition (bitField w 31 28)
  in if testBit w 25
       then decodeLoadStoreReg w cond
       else decodeLoadStoreImm w cond

decodeLoadStoreMultiple :: Word32 -> Instruction
decodeLoadStoreMultiple w =
  let cond = decodeCondition (bitField w 31 28)
      p    = testBit w 24
      u    = testBit w 23
      s    = testBit w 22
      ww   = testBit w 21
      l    = testBit w 20
      rn   = fromIntegral (bitField w 19 16)
      list = fromIntegral (bitField w 15 0)
  in IBlock cond p u s ww l rn list

decodeLoadStoreMisc :: Word32 -> Instruction
decodeLoadStoreMisc w =
  let cond = decodeCondition (bitField w 31 28)
      p    = testBit w 24
      u    = testBit w 23
      i    = testBit w 22
      ww   = testBit w 21
      l    = testBit w 20
      rn   = fromIntegral (bitField w 19 16)
      rd   = fromIntegral (bitField w 15 12)
      sBit = testBit w 6
      hBit = testBit w 5
      idx  = if p then PreIndex else PostIndex
      off  = if i
               then OpImm ((bitField w 11 8 `shiftL` 4) .|. bitField w 3 0) Nothing
               else OpRegImm (fromIntegral (bitField w 3 0)) LSL 0
      sz   = case (sBit, hBit, l) of
               (False, True,  True)  -> SzHalf
               (False, True,  False) -> SzHalf
               (True,  False, True)  -> SzSignedByte
               (True,  True,  True)  -> SzSignedHalf
               _                     -> SzHalf
      load = case (sBit, hBit, l) of
               (False, True, False) -> False
               _                    -> True
  in IMem cond load sz idx u (ww || not p) rn rd off

decodeBranch :: Word32 -> Instruction
decodeBranch w =
  let cond = decodeCondition (bitField w 31 28)
      link = testBit w 24
      off  = signExtend 24 (bitField w 23 0)
  in IBranch cond link off

decodeBranchExchange :: Word32 -> Instruction
decodeBranchExchange w =
  let cond = decodeCondition (bitField w 31 28)
      rm   = fromIntegral (bitField w 3 0)
  in IBx cond rm

decodeMultiplyAccumulate :: Word32 -> Instruction
decodeMultiplyAccumulate w
  | not (testBit w 23) =
      let cond = decodeCondition (bitField w 31 28)
          acc  = testBit w 21
          s    = testBit w 20
          rd   = fromIntegral (bitField w 19 16)
          rn   = fromIntegral (bitField w 15 12)
          rs   = fromIntegral (bitField w 11 8)
          rm   = fromIntegral (bitField w 3 0)
      in IMul cond acc s rd rn rs rm
  | otherwise =
      let cond = decodeCondition (bitField w 31 28)
          sg   = testBit w 22
          acc  = testBit w 21
          s    = testBit w 20
          rdHi = fromIntegral (bitField w 19 16)
          rdLo = fromIntegral (bitField w 15 12)
          rs   = fromIntegral (bitField w 11 8)
          rm   = fromIntegral (bitField w 3 0)
      in IMulLong cond sg acc s rdHi rdLo rs rm

decodeMSRImmediate :: Word32 -> Instruction
decodeMSRImmediate w =
  let cond = decodeCondition (bitField w 31 28)
      spsr = testBit w 22
      mask = fromIntegral (bitField w 19 16)
      rot  = fromIntegral (bitField w 11 8) :: Int
      imm8 = bitField w 7 0
      val  = imm8 `rotateR` (rot * 2)
  in IMsr cond spsr mask (OpImm val Nothing)

decodeMSRRegister :: Word32 -> Instruction
decodeMSRRegister w =
  let cond = decodeCondition (bitField w 31 28)
      spsr = testBit w 22
      mask = fromIntegral (bitField w 19 16)
      rm   = fromIntegral (bitField w 3 0)
  in IMsr cond spsr mask (OpRegImm rm LSL 0)

decodeMRS :: Word32 -> Instruction
decodeMRS w =
  let cond = decodeCondition (bitField w 31 28)
      spsr = testBit w 22
      rd   = fromIntegral (bitField w 15 12)
  in IMrs cond spsr rd
