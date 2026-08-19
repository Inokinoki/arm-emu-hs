-- | Execute a decoded ARM or Thumb instruction against a machine snapshot.
module Execute
  ( stepInstruction
  ) where

import Data.Bits
import Data.Int (Int32)
import Data.Word

import Core
import Instruction
import Memory
import Types

-- | Apply one already-fetched instruction.  The program counter in @cpu@
-- must already point at the following instruction (as 'fetch' leaves it).
stepInstruction :: ArchProfile -> Core -> Memory -> Instruction
                -> (Core, Memory, HaltReason)
stepInstruction profile cpu mem ins
  | needsCond ins && not (conditionHolds cpu (condOf ins)) = (cpu, mem, Running)
  | otherwise = go ins
  where
    go (IAlu _ op s rn rd op2) = execAlu cpu mem op s rn rd op2
    go (IMul _ acc s rd rn rs rm) = execMul cpu mem acc s rd rn rs rm
    go (IMulLong _ sg acc s rdHi rdLo rs rm) =
      execMulLong cpu mem sg acc s rdHi rdLo rs rm
    go (IBranch _ link off) = execBranch cpu mem link off
    go (IBx _ rm) =
      (writePCInterwork cpu (readReg cpu rm), mem, Running)
    go (IBlxReg _ rm) =
      let next = getReg cpu 15
          lr   = if inThumb cpu then next .|. 1 else next
          cpu' = setReg cpu 14 lr
      in (writePCInterwork cpu' (readReg cpu rm), mem, Running)
    go (IBlxImm off h) = execBlxImm cpu mem off h
    go (IClz _ rd rm) =
      let val = readReg cpu rm
          n   = fromIntegral (countLeadingZeros val) :: Word32
      in (setReg cpu rd n, mem, Running)
    go (ISwp _ byte rd rn rm) = execSwp cpu mem byte rd rn rm
    go (IMem _ load sz idx up wb rn rd off) =
      execMem profile cpu mem load sz idx up wb rn rd off
    go (IBlock _ p u s w l rn list) =
      execBlock profile cpu mem p u s w l rn list
    go (IMrs _ spsr rd) =
      let val = if spsr then getSpsr cpu else getCpsr cpu
      in (setReg cpu rd val, mem, Running)
    go (IMsr _ spsr mask src) = execMsr cpu mem spsr mask src
    go (ISwi _ n) = (cpu, mem, HaltedSwi n)
    go (IThumbBlHigh off) =
      let lr = readReg cpu 15 + fromIntegral (off `shiftL` 12)
      in (setReg cpu 14 lr, mem, Running)
    go (IThumbBlLow off) =
      let next   = getReg cpu 15
          target = getReg cpu 14 + (off `shiftL` 1)
          cpu'   = setReg cpu 14 (next .|. 1)
      in (writePC cpu' target, mem, Running)
    go (IA64 _) = (cpu, mem, UndefinedInstruction 0)
    go (IUndefined w) = (cpu, mem, UndefinedInstruction w)

needsCond :: Instruction -> Bool
needsCond IThumbBlHigh{} = False
needsCond IThumbBlLow{}  = False
needsCond IBlxImm{}      = False
needsCond IA64{}         = False
needsCond IUndefined{}   = False
needsCond _              = True

condOf :: Instruction -> Condition
condOf (IAlu c _ _ _ _ _)         = c
condOf (IMul c _ _ _ _ _ _)       = c
condOf (IMulLong c _ _ _ _ _ _ _) = c
condOf (IBranch c _ _)            = c
condOf (IBx c _)                  = c
condOf (IBlxReg c _)              = c
condOf (IClz c _ _)               = c
condOf (ISwp c _ _ _ _)           = c
condOf (IMem c _ _ _ _ _ _ _ _)   = c
condOf (IBlock c _ _ _ _ _ _ _)   = c
condOf (IMrs c _ _)               = c
condOf (IMsr c _ _ _)             = c
condOf (ISwi c _)                 = c
condOf _                          = AL_

evalShifter :: Core -> Operand2 -> (Word32, Bool)
evalShifter cpu (OpImm imm mc) = (imm, maybe (getC cpu) id mc)
evalShifter cpu (OpRegImm rm sh amt) =
  shiftImm (readReg cpu rm) sh (fromIntegral amt) (getC cpu)
evalShifter cpu (OpRegReg rm sh rs) =
  let amount = fromIntegral (readReg cpu rs .&. 0xFF) :: Int
  in shiftReg (readReg cpu rm) sh amount (getC cpu)

shiftImm :: Word32 -> ShiftKind -> Int -> Bool -> (Word32, Bool)
shiftImm val sh amt oldC = case sh of
  LSL -> if amt == 0 then (val, oldC)
         else (val `shiftL` amt, testBit val (32 - amt))
  LSR -> if amt == 0 then (0, testBit val 31)
         else (val `shiftR` amt, testBit val (amt - 1))
  ASR -> if amt == 0 then asr32 val 32
         else asr32 val amt
  ROR -> if amt == 0 then rrx val oldC
         else (val `rotateR` amt, testBit val (amt - 1))
  RRX -> rrx val oldC

shiftReg :: Word32 -> ShiftKind -> Int -> Bool -> (Word32, Bool)
shiftReg val sh amt oldC
  | amt == 0 = (val, oldC)
  | otherwise = case sh of
      LSL | amt < 32  -> (val `shiftL` amt, testBit val (32 - amt))
          | amt == 32 -> (0, testBit val 0)
          | otherwise -> (0, False)
      LSR | amt < 32  -> (val `shiftR` amt, testBit val (amt - 1))
          | amt == 32 -> (0, testBit val 31)
          | otherwise -> (0, False)
      ASR | amt < 32  -> asr32 val amt
          | otherwise -> asr32 val 32
      ROR ->
        let a = amt `mod` 32
        in if a == 0
             then (val, testBit val 31)
             else (val `rotateR` a, testBit val (a - 1))
      RRX -> rrx val oldC

asr32 :: Word32 -> Int -> (Word32, Bool)
asr32 val amt =
  let signed = fromIntegral val :: Int32
      amt'   = min 32 amt
      carry  = testBit val (min 31 (amt - 1))
      result = fromIntegral (signed `shiftR` amt') :: Word32
  in (result, if amt >= 32 then testBit val 31 else carry)

rrx :: Word32 -> Bool -> (Word32, Bool)
rrx val oldC =
  let res = (val `shiftR` 1) .|. (if oldC then bit 31 else 0)
  in (res, testBit val 0)

execAlu :: Core -> Memory -> AluOp -> Bool -> Int -> Int -> Operand2
        -> (Core, Memory, HaltReason)
execAlu cpu mem op s rn rd op2 =
  let aRaw = readReg cpu rn
      a    = if rn == 15 && inThumb cpu then aRaw .&. complement 2 else aRaw
      (b, shC) = evalShifter cpu op2
      oldC = getC cpu
      oldV = getV cpu
      (result, c, v) = alu op a b oldC shC oldV
      n = testBit result 31
      z = result == 0
      cpuFlags
        | s         = setNZCV n z c v cpu
        | otherwise = cpu
  in if isTestOp op
       then (cpuFlags, mem, Running)
       else (writeAluDest cpuFlags s rd result, mem, Running)

writeAluDest :: Core -> Bool -> Int -> Word32 -> Core
writeAluDest cpu s rd result
  | rd /= 15  = setReg cpu rd result
  | s         =
      let restored = setCpsr cpu (getSpsr cpu)
      in writePC restored result
  | otherwise = writePC cpu result

alu :: AluOp -> Word32 -> Word32 -> Bool -> Bool -> Bool
    -> (Word32, Bool, Bool)
alu op a b oldC shC oldV = case op of
  AND -> (a .&. b, shC, oldV)
  EOR -> (a `xor` b, shC, oldV)
  ORR -> (a .|. b, shC, oldV)
  BIC -> (a .&. complement b, shC, oldV)
  MOV -> (b, shC, oldV)
  MVN -> (complement b, shC, oldV)
  TST -> (a .&. b, shC, oldV)
  TEQ -> (a `xor` b, shC, oldV)
  ADD -> add32 a b False
  CMN -> add32 a b False
  ADC -> add32 a b oldC
  SUB -> sub32 a b True
  CMP -> sub32 a b True
  SBC -> sub32 a b oldC
  RSB -> sub32 b a True
  RSC -> sub32 b a oldC

add32 :: Word32 -> Word32 -> Bool -> (Word32, Bool, Bool)
add32 a b cin =
  let s   = (fromIntegral a :: Word64) + fromIntegral b + if cin then 1 else 0
      res = fromIntegral s :: Word32
      carry = s > 0xFFFFFFFF
      ov = (testBit a 31 == testBit b 31) && (testBit a 31 /= testBit res 31)
  in (res, carry, ov)

sub32 :: Word32 -> Word32 -> Bool -> (Word32, Bool, Bool)
sub32 a b cin = add32 a (complement b) cin

execMul :: Core -> Memory -> Bool -> Bool -> Int -> Int -> Int -> Int
        -> (Core, Memory, HaltReason)
execMul cpu mem acc s rd rn rs rm =
  let prod = readReg cpu rm * readReg cpu rs
      result = if acc then prod + readReg cpu rn else prod
      cpu' = setReg cpu rd result
      cpuF = if s then setNZCV (testBit result 31) (result == 0) (getC cpu) (getV cpu) cpu'
                  else cpu'
  in (cpuF, mem, Running)

execMulLong :: Core -> Memory -> Bool -> Bool -> Bool -> Int -> Int -> Int -> Int
            -> (Core, Memory, HaltReason)
execMulLong cpu mem sg acc s rdHi rdLo rs rm =
  let a = readReg cpu rm
      b = readReg cpu rs
      prod :: Integer
      prod = if sg
               then toSigned a * toSigned b
               else toInteger a * toInteger b
      accV = if acc
               then prod + toInteger (readReg cpu rdHi) * 0x100000000 + toInteger (readReg cpu rdLo)
               else prod
      lo = fromIntegral accV :: Word32
      hi = fromIntegral (accV `shiftR` 32) :: Word32
      cpu1 = setReg (setReg cpu rdLo lo) rdHi hi
      z = lo == 0 && hi == 0
      cpuF = if s then setNZCV (testBit hi 31) z (getC cpu) (getV cpu) cpu1 else cpu1
  in (cpuF, mem, Running)

toSigned :: Word32 -> Integer
toSigned w = fromIntegral (fromIntegral w :: Int32)

execBranch :: Core -> Memory -> Bool -> Int32 -> (Core, Memory, HaltReason)
execBranch cpu mem link off =
  let pc   = readReg cpu 15
      next = getReg cpu 15
      target = if inThumb cpu
                 then pc + fromIntegral (off `shiftL` 1)
                 else pc + fromIntegral (off `shiftL` 2)
      cpu' = if link then setReg cpu 14 next else cpu
  in (writePC cpu' target, mem, Running)

execBlxImm :: Core -> Memory -> Int32 -> Bool -> (Core, Memory, HaltReason)
execBlxImm cpu mem off h =
  let pc     = readReg cpu 15
      next   = getReg cpu 15
      target = pc + fromIntegral (off `shiftL` 2) + if h then 2 else 0
      cpu'   = setReg cpu 14 next
  in (writePCInterwork cpu' (target .|. 1), mem, Running)

execSwp :: Core -> Memory -> Bool -> Int -> Int -> Int
        -> (Core, Memory, HaltReason)
execSwp cpu mem byte rd rn rm =
  let addr = readReg cpu rn
      src  = readReg cpu rm
  in if byte
       then let old = fromIntegral (read8 mem addr) :: Word32
                mem' = write8 mem addr (fromIntegral src)
            in (setReg cpu rd old, mem', Running)
       else let old = read32 mem (addr .&. complement 3)
                mem' = write32 mem (addr .&. complement 3) src
            in (setReg cpu rd old, mem', Running)

execMem :: ArchProfile -> Core -> Memory -> Bool -> MemSize -> Indexing
        -> Bool -> Bool -> Int -> Int -> Operand2
        -> (Core, Memory, HaltReason)
execMem profile cpu mem load sz idx up wb rn rd off =
  let baseRaw = readReg cpu rn
      base    = if rn == 15 && inThumb cpu then baseRaw .&. complement 2 else baseRaw
      (offset, _) = evalShifter cpu off
      delta   = if up then offset else negate offset
      addr    = case idx of
                  PreIndex  -> base + delta
                  PostIndex -> base
      wbAddr  = base + delta
      (cpu1, mem1) = transfer profile cpu mem load sz addr rd
      cpu2 = if wb && rn /= 15 then setReg cpu1 rn wbAddr else cpu1
  in (cpu2, mem1, Running)

transfer :: ArchProfile -> Core -> Memory -> Bool -> MemSize -> Word32 -> Int
         -> (Core, Memory)
transfer profile cpu mem load sz addr rd
  | load =
      let val = case sz of
            SzWord       -> ldrWord mem addr
            SzByte       -> fromIntegral (read8 mem addr)
            SzHalf       -> fromIntegral (read16 mem (addr .&. complement 1))
            SzSignedByte -> signExt 8 (fromIntegral (read8 mem addr))
            SzSignedHalf -> signExt 16 (fromIntegral (read16 mem (addr .&. complement 1)))
            SzDWord      -> fromIntegral (read32 mem addr)
          cpu' = if rd == 15
                   then if profile == ARMv5TE
                          then writePCInterwork cpu val
                          else writePC cpu val
                   else setReg cpu rd val
      in (cpu', mem)
  | otherwise =
      let src = readReg cpu rd
          mem' = case sz of
            SzByte       -> write8 mem addr (fromIntegral src)
            SzHalf       -> write16 mem (addr .&. complement 1) (fromIntegral src)
            SzSignedByte -> write8 mem addr (fromIntegral src)
            SzSignedHalf -> write16 mem (addr .&. complement 1) (fromIntegral src)
            SzWord       -> write32 mem addr src
            SzDWord      -> write32 mem addr src
      in (cpu, mem')

ldrWord :: Memory -> Word32 -> Word32
ldrWord mem addr =
  let aligned = addr .&. complement 3
      rot     = fromIntegral ((addr .&. 3) * 8) :: Int
  in read32 mem aligned `rotateR` rot

signExt :: Int -> Word32 -> Word32
signExt width u =
  let sign = testBit u (width - 1)
      ext  = complement ((1 `shiftL` width) - 1)
  in if sign then u .|. ext else u .&. ((1 `shiftL` width) - 1)

execBlock :: ArchProfile -> Core -> Memory -> Bool -> Bool -> Bool -> Bool
          -> Bool -> Int -> Word16
          -> (Core, Memory, HaltReason)
execBlock profile cpu mem p u s w l rn list =
  let regs  = [r | r <- [0..15], testBit list r]
      n     = fromIntegral (length regs) :: Word32
      base  = readReg cpu rn
      start = case (p, u) of
                (False, True)  -> base
                (True,  True)  -> base + 4
                (False, False) -> base - 4 * n + 4
                (True,  False) -> base - 4 * n
      wbVal = if u then base + 4 * n else base - 4 * n
      (cpu1, mem1) = foldl (xfer l) (cpu, mem) (zip regs (iterate (+4) start))
      cpu2
        | w && not (l && testBit list rn) = setReg cpu1 rn wbVal
        | otherwise                       = cpu1
      cpu3
        | s && l && testBit list 15 = setCpsr cpu2 (getSpsr cpu2)
        | otherwise                 = cpu2
  in (cpu3, mem1, Running)
  where
    xfer load (c, m) (r, addr)
      | load =
          let val = read32 m addr
              c'  = if r == 15
                      then if profile == ARMv5TE
                             then writePCInterwork c val
                             else writePC c val
                      else setReg c r val
          in (c', m)
      | otherwise = (c, write32 m addr (readReg c r))

execMsr :: Core -> Memory -> Bool -> Word8 -> Operand2
        -> (Core, Memory, HaltReason)
execMsr cpu mem spsr mask src =
  let (val, _) = evalShifter cpu src
      fm = fieldMask mask
      fm' = if cpuMode cpu == Usr then fm .&. 0xF0000000 else fm
      old = if spsr then getSpsr cpu else getCpsr cpu
      new = (old .&. complement fm') .|. (val .&. fm')
      cpu' = if spsr then setSpsr cpu new else setCpsr cpu new
  in (cpu', mem, Running)

fieldMask :: Word8 -> Word32
fieldMask mask =
      (if testBit mask 0 then 0x000000FF else 0)
  .|. (if testBit mask 1 then 0x0000FF00 else 0)
  .|. (if testBit mask 2 then 0x00FF0000 else 0)
  .|. (if testBit mask 3 then 0xFF000000 else 0)
