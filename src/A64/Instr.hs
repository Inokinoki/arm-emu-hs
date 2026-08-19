-- | Decoded A64 (AArch64) instructions.
module A64.Instr
  ( A64Operand(..)
  , A64MoveK(..)
  , A64Instr(..)
  , prettyA64
  , xReg
  ) where

import Data.Int (Int32)
import Data.Word
import Types

data A64Operand
  = A64OpImm Word64
  | A64OpReg Int ShiftKind Word8
  deriving (Eq, Show)

data A64MoveK = Movz | Movn | Movk
  deriving (Eq, Show)

data A64Instr
  = A64AddSub Bool Bool Bool Bool Int Int A64Operand
    -- ^ sf, isSub, setFlags, rnIsSP, rn, rd, op2
  | A64Logic Bool AluOp Bool Int Int A64Operand
    -- ^ sf, AND/ORR/EOR/BIC, setFlags, rn, rd, op2
  | A64MovWide A64MoveK Bool Int Int Word16
    -- ^ kind, sf, rd, hw (0–3), imm16
  | A64ShiftVar Bool ShiftKind Int Int Int
    -- ^ sf, kind, rd, rn, rm
  | A64Madd Bool Int Int Int Int
    -- ^ sf, rd, rn, rm, ra
  | A64B Bool Int32
    -- ^ link, signed imm26 (instruction units)
  | A64BCond Condition Int32
  | A64Br Bool Int
    -- ^ link, rn
  | A64Ret Int
  | A64Cbz Bool Bool Int Int32
    -- ^ sf, isCbnz, rt, imm19
  | A64LdSt Bool MemSize Int Int Word32
    -- ^ load, size, rn, rt, byte offset (already scaled)
  | A64Svc Word16
  | A64Nop
  | A64Udf Word32
  deriving (Eq, Show)

xReg :: Bool -> Int -> String
xReg sf n
  | n == 31 && sf = "xzr"
  | n == 31       = "wzr"
  | sf            = "x" ++ show n
  | otherwise     = "w" ++ show n

spReg :: Bool -> Int -> String
spReg sf n
  | n == 31 && sf = "sp"
  | n == 31       = "wsp"
  | otherwise     = xReg sf n

prettyA64 :: A64Instr -> String
prettyA64 ins = case ins of
  A64AddSub sf sub s spN rn rd op2 ->
    let name = (if sub then "SUB" else "ADD") ++ (if s then "S" else "")
        d    = if s && rd == 31 then xReg sf rd else if spN && rd == 31 then spReg sf rd else xReg sf rd
        n    = if spN then spReg sf rn else xReg sf rn
    in name ++ " " ++ d ++ ", " ++ n ++ ", " ++ prettyOp sf op2
  A64Logic sf op s rn rd op2 ->
    aluMnemonic op ++ (if s then "S" else "") ++ " "
      ++ xReg sf rd ++ ", " ++ xReg sf rn ++ ", " ++ prettyOp sf op2
  A64MovWide k sf rd hw imm ->
    let mnem = case k of
          Movz -> "MOVZ"
          Movn -> "MOVN"
          Movk -> "MOVK"
    in mnem ++ " " ++ xReg sf rd ++ ", #" ++ show imm
      ++ (if hw == 0 then "" else ", LSL #" ++ show (hw * 16))
  A64ShiftVar sf sh rd rn rm ->
    show sh ++ "V " ++ xReg sf rd ++ ", " ++ xReg sf rn ++ ", " ++ xReg sf rm
  A64Madd sf rd rn rm ra ->
    if ra == 31
      then "MUL " ++ xReg sf rd ++ ", " ++ xReg sf rn ++ ", " ++ xReg sf rm
      else "MADD " ++ xReg sf rd ++ ", " ++ xReg sf rn ++ ", "
            ++ xReg sf rm ++ ", " ++ xReg sf ra
  A64B link off ->
    (if link then "BL" else "B") ++ " #" ++ show off
  A64BCond cond off ->
    "B." ++ conditionMnemonic cond ++ " #" ++ show off
  A64Br link rn ->
    (if link then "BLR" else "BR") ++ " " ++ xReg True rn
  A64Ret rn ->
    "RET " ++ xReg True rn
  A64Cbz sf nz rt off ->
    (if nz then "CBNZ" else "CBZ") ++ " " ++ xReg sf rt ++ ", #" ++ show off
  A64LdSt load sz rn rt off ->
    let sf = sz == SzDWord
        mnem = (if load then "LDR" else "STR") ++ sizeS sz
    in mnem ++ " " ++ xReg sf rt ++ ", [" ++ spReg True rn ++ ", #" ++ show off ++ "]"
  A64Svc n ->
    "SVC #" ++ show n
  A64Nop ->
    "NOP"
  A64Udf w ->
    "UDF #" ++ show w
  where
    sizeS sz = case sz of
      SzByte -> "B"
      SzHalf -> "H"
      SzWord -> ""
      SzDWord -> ""
      SzSignedByte -> "SB"
      SzSignedHalf -> "SH"

prettyOp :: Bool -> A64Operand -> String
prettyOp _  (A64OpImm imm) = "#" ++ show imm
prettyOp sf (A64OpReg rm sh amt) =
  xReg sf rm ++ (if amt == 0 then "" else ", " ++ show sh ++ " #" ++ show amt)
