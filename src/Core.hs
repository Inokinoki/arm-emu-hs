{-# LANGUAGE StrictData #-}

-- | ARM7-style register file with mode banking and CPSR/SPSR.
module Core
  ( Register
  , Core(..)
  , resetCore
  , cpuMode
  , inThumb
  , currentIsa
  , setIsa
  , getReg
  , setReg
  , readReg
  , writePC
  , writePCInterwork
  , getCpsr
  , setCpsr
  , getSpsr
  , setSpsr
  , getN, getZ, getC, getV
  , setNZCV
  , setFlagBits
  , conditionHolds
  ) where

import Data.Bits
import Data.Word
import Types

type Register = Word32

-- | All architectural registers, including banked copies used by exception modes.
data Core = Core
  { rUsr    :: [Register]  -- ^ R0–R15 (R8–R14 are the user/system bank)
  , rFiq    :: [Register]  -- ^ FIQ R8–R14
  , rSvc    :: [Register]  -- ^ SVC R13–R14
  , rAbt    :: [Register]  -- ^ ABT R13–R14
  , rIrq    :: [Register]  -- ^ IRQ R13–R14
  , rUnd    :: [Register]  -- ^ UND R13–R14
  , cpsr    :: Register
  , spsrFiq :: Register
  , spsrSvc :: Register
  , spsrAbt :: Register
  , spsrIrq :: Register
  , spsrUnd :: Register
  } deriving (Eq, Show)

zeros :: Int -> [Register]
zeros n = replicate n 0

-- | Reset to System mode, ARM state, all registers cleared.
resetCore :: Core
resetCore = Core
  { rUsr    = zeros 16
  , rFiq    = zeros 7
  , rSvc    = zeros 2
  , rAbt    = zeros 2
  , rIrq    = zeros 2
  , rUnd    = zeros 2
  , cpsr    = bitsFromMode Sys
  , spsrFiq = 0
  , spsrSvc = 0
  , spsrAbt = 0
  , spsrIrq = 0
  , spsrUnd = 0
  }

cpuMode :: Core -> CpuMode
cpuMode cpu = modeFromBits (cpsr cpu)

inThumb :: Core -> Bool
inThumb cpu = testBit (cpsr cpu) 5

currentIsa :: Core -> Isa
currentIsa cpu = if inThumb cpu then ThumbIsa else ArmIsa

setIsa :: Isa -> Core -> Core
setIsa isa cpu =
  cpu { cpsr = if isa == ThumbIsa
                 then setBit   (cpsr cpu) 5
                 else clearBit (cpsr cpu) 5 }

setAt :: Int -> a -> [a] -> [a]
setAt i x xs =
  case splitAt i xs of
    (pre, _:post) -> pre ++ x : post
    _             -> error "Core.setAt: index out of range"

-- | Read a register as stored (R15 is the address of the *next* instruction).
getReg :: Core -> Int -> Register
getReg cpu n
  | n < 0 || n > 15 = error "Core.getReg: invalid register"
  | n == 15         = rUsr cpu !! 15
  | n < 8           = rUsr cpu !! n
  | n <= 12         = if cpuMode cpu == Fiq
                        then rFiq cpu !! (n - 8)
                        else rUsr cpu !! n
  | otherwise       = case cpuMode cpu of
      Fiq -> rFiq cpu !! (n - 8)
      Svc -> rSvc cpu !! (n - 13)
      Abt -> rAbt cpu !! (n - 13)
      Irq -> rIrq cpu !! (n - 13)
      Und -> rUnd cpu !! (n - 13)
      _   -> rUsr cpu !! n

setReg :: Core -> Int -> Register -> Core
setReg cpu n v
  | n < 0 || n > 15 = error "Core.setReg: invalid register"
  | n == 15         = cpu { rUsr = setAt 15 v (rUsr cpu) }
  | n < 8           = cpu { rUsr = setAt n v (rUsr cpu) }
  | n <= 12         = if cpuMode cpu == Fiq
                        then cpu { rFiq = setAt (n - 8) v (rFiq cpu) }
                        else cpu { rUsr = setAt n v (rUsr cpu) }
  | otherwise       = case cpuMode cpu of
      Fiq -> cpu { rFiq = setAt (n - 8) v (rFiq cpu) }
      Svc -> cpu { rSvc = setAt (n - 13) v (rSvc cpu) }
      Abt -> cpu { rAbt = setAt (n - 13) v (rAbt cpu) }
      Irq -> cpu { rIrq = setAt (n - 13) v (rIrq cpu) }
      Und -> cpu { rUnd = setAt (n - 13) v (rUnd cpu) }
      _   -> cpu { rUsr = setAt n v (rUsr cpu) }

-- | Architectural read of a register during execute.  R15 is PC+8 (ARM)
-- or PC+4 (Thumb) relative to the instruction being executed.
readReg :: Core -> Int -> Register
readReg cpu n
  | n == 15   = getReg cpu 15 + if inThumb cpu then 2 else 4
  | otherwise = getReg cpu n

-- | Write R15 without changing instruction set; align according to current ISA.
writePC :: Core -> Register -> Core
writePC cpu v =
  let aligned = if inThumb cpu then v .&. complement 1 else v .&. complement 3
  in setReg cpu 15 aligned

-- | Interworking write of R15 (BX, BLX, and ARMv5 loads to PC).
writePCInterwork :: Core -> Register -> Core
writePCInterwork cpu v
  | testBit v 0 = setReg (setIsa ThumbIsa cpu) 15 (v .&. complement 1)
  | otherwise   = setReg (setIsa ArmIsa   cpu) 15 (v .&. complement 3)

getCpsr :: Core -> Register
getCpsr = cpsr

setCpsr :: Core -> Register -> Core
setCpsr cpu v = cpu { cpsr = v }

getSpsr :: Core -> Register
getSpsr cpu = case cpuMode cpu of
  Fiq -> spsrFiq cpu
  Svc -> spsrSvc cpu
  Abt -> spsrAbt cpu
  Irq -> spsrIrq cpu
  Und -> spsrUnd cpu
  _   -> 0

setSpsr :: Core -> Register -> Core
setSpsr cpu v = case cpuMode cpu of
  Fiq -> cpu { spsrFiq = v }
  Svc -> cpu { spsrSvc = v }
  Abt -> cpu { spsrAbt = v }
  Irq -> cpu { spsrIrq = v }
  Und -> cpu { spsrUnd = v }
  _   -> cpu

getN, getZ, getC, getV :: Core -> Bool
getN cpu = testBit (cpsr cpu) 31
getZ cpu = testBit (cpsr cpu) 30
getC cpu = testBit (cpsr cpu) 29
getV cpu = testBit (cpsr cpu) 28

setNZCV :: Bool -> Bool -> Bool -> Bool -> Core -> Core
setNZCV n z c v cpu =
  let raw  = cpsr cpu .&. complement 0xF0000000
      bits = (if n then bit 31 else 0)
         .|. (if z then bit 30 else 0)
         .|. (if c then bit 29 else 0)
         .|. (if v then bit 28 else 0)
  in cpu { cpsr = raw .|. bits }

setFlagBits :: Word32 -> Word32 -> Core -> Core
setFlagBits mask value cpu =
  cpu { cpsr = (cpsr cpu .&. complement mask) .|. (value .&. mask) }

conditionHolds :: Core -> Condition -> Bool
conditionHolds cpu cond =
  let n = getN cpu
      z = getZ cpu
      c = getC cpu
      v = getV cpu
  in case cond of
    EQ_ -> z
    NE_ -> not z
    CS_ -> c
    CC_ -> not c
    MI_ -> n
    PL_ -> not n
    VS_ -> v
    VC_ -> not v
    HI_ -> c && not z
    LS_ -> not c || z
    GE_ -> n == v
    LT_ -> n /= v
    GT_ -> not z && n == v
    LE_ -> z || n /= v
    AL_ -> True
    NV_ -> False
