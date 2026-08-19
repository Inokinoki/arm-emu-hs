-- | Shared enumerations for the ARM7-family emulator.
module Types
  ( Isa(..)
  , ArchProfile(..)
  , CpuMode(..)
  , Condition(..)
  , AluOp(..)
  , ShiftKind(..)
  , MemSize(..)
  , HaltReason(..)
  , modeBits
  , modeFromBits
  , bitsFromMode
  , decodeCondition
  , conditionMnemonic
  , aluMnemonic
  , aluFromOpcode
  , opcodeFromAlu
  , isTestOp
  ) where

import Data.Bits ((.&.))
import Data.Word

-- | Instruction set currently selected by CPSR.T (A32/Thumb) or AArch64.
data Isa = ArmIsa | ThumbIsa | A64Isa
  deriving (Eq, Show)

-- | Architectural profile.  ARMv4T is ARM7TDMI; ARMv5TE adds BLX/CLZ
-- and interworking on loads to R15.  AArch64 is the 64-bit A64 ISA.
data ArchProfile = ARMv4T | ARMv5TE | AArch64
  deriving (Eq, Show)

data CpuMode
  = Usr
  | Fiq
  | Irq
  | Svc
  | Abt
  | Und
  | Sys
  deriving (Eq, Show)

data Condition
  = EQ_ | NE_ | CS_ | CC_ | MI_ | PL_ | VS_ | VC_
  | HI_ | LS_ | GE_ | LT_ | GT_ | LE_ | AL_ | NV_
  deriving (Eq, Show, Enum, Bounded)

data AluOp
  = AND | EOR | SUB | RSB | ADD | ADC | SBC | RSC
  | TST | TEQ | CMP | CMN | ORR | MOV | BIC | MVN
  deriving (Eq, Show, Enum, Bounded)

data ShiftKind = LSL | LSR | ASR | ROR | RRX
  deriving (Eq, Show)

data MemSize
  = SzByte
  | SzHalf
  | SzWord
  | SzSignedByte
  | SzSignedHalf
  | SzDWord
  deriving (Eq, Show)

data HaltReason
  = Running
  | HaltedSwi Word32
  | UndefinedInstruction Word32
  | MaxStepsReached
  deriving (Eq, Show)

modeBits :: Word32
modeBits = 0x1F

modeFromBits :: Word32 -> CpuMode
modeFromBits b = case b .&. modeBits of
  0x10 -> Usr
  0x11 -> Fiq
  0x12 -> Irq
  0x13 -> Svc
  0x17 -> Abt
  0x1B -> Und
  0x1F -> Sys
  _    -> Usr

bitsFromMode :: CpuMode -> Word32
bitsFromMode m = case m of
  Usr -> 0x10
  Fiq -> 0x11
  Irq -> 0x12
  Svc -> 0x13
  Abt -> 0x17
  Und -> 0x1B
  Sys -> 0x1F

decodeCondition :: Word32 -> Condition
decodeCondition n = toEnum (fromIntegral (n .&. 0xF))

conditionMnemonic :: Condition -> String
conditionMnemonic c = case c of
  EQ_ -> "EQ"
  NE_ -> "NE"
  CS_ -> "CS"
  CC_ -> "CC"
  MI_ -> "MI"
  PL_ -> "PL"
  VS_ -> "VS"
  VC_ -> "VC"
  HI_ -> "HI"
  LS_ -> "LS"
  GE_ -> "GE"
  LT_ -> "LT"
  GT_ -> "GT"
  LE_ -> "LE"
  AL_ -> ""
  NV_ -> "NV"

aluMnemonic :: AluOp -> String
aluMnemonic = show

aluFromOpcode :: Word32 -> AluOp
aluFromOpcode n = toEnum (fromIntegral (n .&. 0xF))

opcodeFromAlu :: AluOp -> Word32
opcodeFromAlu = fromIntegral . fromEnum

isTestOp :: AluOp -> Bool
isTestOp op = op `elem` [TST, TEQ, CMP, CMN]
