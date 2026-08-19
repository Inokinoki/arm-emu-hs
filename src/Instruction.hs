-- | Decoded instruction representation shared by ARM and Thumb.
module Instruction
  ( Operand2(..)
  , Indexing(..)
  , Instruction(..)
  , Encoded(..)
  , prettyInstruction
  ) where

import Data.Int (Int32)
import Data.Word
import A64.Instr
import Types

-- | Second operand of a data-processing instruction (barrel shifter).
data Operand2
  = OpImm Word32 (Maybe Bool)
    -- ^ Expanded immediate.  @Just c@ is the shifter carry; @Nothing@
    -- means leave C unchanged (rotate-by-0 ARM immediate, or Thumb).
  | OpRegImm Int ShiftKind Word8
    -- ^ @Rm@, shift type, immediate amount (0–31; 0 is special per ARM ARM).
  | OpRegReg Int ShiftKind Int
    -- ^ @Rm@, shift type, @Rs@.
  deriving (Eq, Show)

data Indexing = PreIndex | PostIndex
  deriving (Eq, Show)

-- | Unified IR.  Thumb encodings are lowered into the same constructors
-- (always with 'AL_' unless the Thumb opcode is itself conditional).
data Instruction
  = IAlu Condition AluOp Bool Int Int Operand2
    -- ^ cond, opcode, S, Rn, Rd, operand2
  | IMul Condition Bool Bool Int Int Int Int
    -- ^ cond, accumulate, S, Rd, Rn, Rs, Rm
  | IMulLong Condition Bool Bool Bool Int Int Int Int
    -- ^ cond, signed, accumulate, S, RdHi, RdLo, Rs, Rm
  | IBranch Condition Bool Int32
    -- ^ cond, link, signed 24-bit offset (instruction encoding)
  | IBx Condition Int
  | IBlxReg Condition Int
  | IBlxImm Int32 Bool
    -- ^ signed 24-bit offset, H bit
  | IClz Condition Int Int
    -- ^ Rd, Rm
  | ISwp Condition Bool Int Int Int
    -- ^ byte?, Rd, Rn, Rm
  | IMem Condition Bool MemSize Indexing Bool Bool Int Int Operand2
    -- ^ cond, load, size, indexing, up, writeback, Rn, Rd, offset
  | IBlock Condition Bool Bool Bool Bool Bool Int Word16
    -- ^ cond, P, U, S, W, L, Rn, register list
  | IMrs Condition Bool Int
    -- ^ SPSR?, Rd
  | IMsr Condition Bool Word8 Operand2
    -- ^ SPSR?, field mask, source
  | ISwi Condition Word32
  | IThumbBlHigh Int32
    -- ^ First half of Thumb BL: LR := PC + sign_extend(offset11)<<12
  | IThumbBlLow Word32
    -- ^ Second half of Thumb BL: PC := LR + (offset11<<1); LR := next|1
  | IA64 A64Instr
  | IUndefined Word32
  deriving (Eq, Show)

-- | Fetched encoding before decode.
data Encoded
  = EncodedARM Word32
  | EncodedThumb Word16
  | EncodedA64 Word32
  deriving (Eq, Show)

prettyInstruction :: Instruction -> String
prettyInstruction ins = case ins of
  IAlu cond op s rn rd op2 ->
    aluMnemonic op ++ condS cond ++ (if s && not (isTestOp op) then "S" else "") ++ " "
      ++ aluArgs op rn rd op2
  IMul cond acc s rd rn rs rm ->
    (if acc then "MLA" else "MUL") ++ condS cond ++ (if s then "S" else "")
      ++ " r" ++ show rd ++ ", r" ++ show rm ++ ", r" ++ show rs
      ++ (if acc then ", r" ++ show rn else "")
  IMulLong cond sg acc s rdHi rdLo rs rm ->
    (if sg then "S" else "U") ++ (if acc then "MLAL" else "MULL")
      ++ condS cond ++ (if s then "S" else "")
      ++ " r" ++ show rdLo ++ ", r" ++ show rdHi
      ++ ", r" ++ show rm ++ ", r" ++ show rs
  IBranch cond link off ->
    (if link then "BL" else "B") ++ condS cond ++ " #" ++ show off
  IBx cond rm ->
    "BX" ++ condS cond ++ " r" ++ show rm
  IBlxReg cond rm ->
    "BLX" ++ condS cond ++ " r" ++ show rm
  IBlxImm off h ->
    "BLX #" ++ show off ++ (if h then "+2" else "")
  IClz cond rd rm ->
    "CLZ" ++ condS cond ++ " r" ++ show rd ++ ", r" ++ show rm
  ISwp cond byte rd rn rm ->
    (if byte then "SWPB" else "SWP") ++ condS cond
      ++ " r" ++ show rd ++ ", r" ++ show rm ++ ", [r" ++ show rn ++ "]"
  IMem cond load sz idx up wb rn rd off ->
    (if load then "LDR" else "STR") ++ sizeS sz ++ condS cond
      ++ " r" ++ show rd ++ ", " ++ prettyAddr idx up wb rn off
  IBlock cond p u s w l rn list ->
    (if l then "LDM" else "STM") ++ condS cond
      ++ (if p == u then (if u then "IB" else "DA") else (if u then "IA" else "DB"))
      ++ " r" ++ show rn ++ (if w then "!" else "")
      ++ (if s then "^" else "") ++ " {" ++ show list ++ "}"
  IMrs cond spsr rd ->
    "MRS" ++ condS cond ++ " r" ++ show rd ++ ", " ++ (if spsr then "SPSR" else "CPSR")
  IMsr cond spsr mask src ->
    "MSR" ++ condS cond ++ " " ++ (if spsr then "SPSR" else "CPSR")
      ++ "_" ++ show mask ++ ", " ++ prettyOp2 src
  ISwi cond n ->
    "SWI" ++ condS cond ++ " #" ++ show n
  IThumbBlHigh off ->
    "BLH #" ++ show off
  IThumbBlLow off ->
    "BLL #" ++ show off
  IA64 i ->
    prettyA64 i
  IUndefined w ->
    "UND #" ++ show w
  where
    condS c = let s = conditionMnemonic c in if null s then "" else s
    aluArgs op rn rd op2
      | isTestOp op          = "r" ++ show rn ++ ", " ++ prettyOp2 op2
      | op `elem` [MOV, MVN] = "r" ++ show rd ++ ", " ++ prettyOp2 op2
      | otherwise            = "r" ++ show rd ++ ", r" ++ show rn ++ ", " ++ prettyOp2 op2
    sizeS sz = case sz of
      SzWord       -> ""
      SzByte       -> "B"
      SzHalf       -> "H"
      SzSignedByte -> "SB"
      SzSignedHalf -> "SH"
      SzDWord      -> "D"

prettyOp2 :: Operand2 -> String
prettyOp2 (OpImm imm _) = "#" ++ show imm
prettyOp2 (OpRegImm rm sh amt) = "r" ++ show rm ++ ", " ++ show sh ++ " #" ++ show amt
prettyOp2 (OpRegReg rm sh rs) = "r" ++ show rm ++ ", " ++ show sh ++ " r" ++ show rs

prettyAddr :: Indexing -> Bool -> Bool -> Int -> Operand2 -> String
prettyAddr idx up wb rn off =
  let sign = if up then "+" else "-"
      o    = prettyOp2 off
  in case idx of
    PreIndex  -> "[r" ++ show rn ++ ", " ++ sign ++ o ++ "]" ++ (if wb then "!" else "")
    PostIndex -> "[r" ++ show rn ++ "], " ++ sign ++ o
