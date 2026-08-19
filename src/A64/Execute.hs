-- | Execute a decoded A64 instruction.
module A64.Execute
  ( execA64
  ) where

import Data.Bits
import Data.Int (Int32, Int64)
import Data.Word

import A64.Core
import A64.Instr
import Address
import Memory
import Types

execA64 :: A64Core -> Memory -> A64Instr -> (A64Core, Memory, HaltReason)
execA64 cpu mem ins = case ins of
  A64AddSub sf sub s spN rn rd op2 ->
    execAddSub cpu mem sf sub s spN rn rd op2
  A64Logic sf op s rn rd op2 ->
    execLogic cpu mem sf op s rn rd op2
  A64MovWide k sf rd hw imm ->
    (execMovWide cpu k sf rd hw imm, mem, Running)
  A64ShiftVar sf sh rd rn rm ->
    (execShiftVar cpu sf sh rd rn rm, mem, Running)
  A64Madd sf rd rn rm ra ->
    (execMadd cpu sf rd rn rm ra, mem, Running)
  A64B link off ->
    execBranch cpu mem link off
  A64BCond cond off
    | a64CondHolds cpu cond -> execBranch cpu mem False off
    | otherwise             -> (cpu, mem, Running)
  A64Br link rn ->
    let t = getX cpu rn
        cpu' = if link then setX cpu 30 (pc cpu) else cpu
    in (cpu' { pc = t }, mem, Running)
  A64Ret rn ->
    (cpu { pc = getX cpu rn }, mem, Running)
  A64Cbz sf nz rt off ->
    let val = getXn sf cpu rt
        z   = val == 0
        takeB = if nz then not z else z
    in if takeB then execBranch cpu mem False off else (cpu, mem, Running)
  A64LdSt load sz rn rt off ->
    execLdSt cpu mem load sz rn rt off
  A64Svc n ->
    (cpu, mem, HaltedSwi (fromIntegral n))
  A64Nop ->
    (cpu, mem, Running)
  A64Udf w ->
    (cpu, mem, UndefinedInstruction w)

evalOp :: Bool -> A64Core -> A64Operand -> Word64
evalOp sf _ (A64OpImm imm) = truncateX sf imm
evalOp sf cpu (A64OpReg rm sh amt) =
  let val = getXn sf cpu rm
      amt' = fromIntegral amt :: Int
      width = if sf then 64 else 32
  in truncateX sf (shift64 val sh amt' width)

shift64 :: Word64 -> ShiftKind -> Int -> Int -> Word64
shift64 val sh amt width
  | amt == 0 = val
  | otherwise =
      let mask = if width == 64 then complement 0 else 0xFFFFFFFF
          v    = val .&. mask
      in case sh of
           LSL -> (v `shiftL` amt) .&. mask
           LSR -> v `shiftR` amt
           ASR ->
             if width == 64
               then fromIntegral ((fromIntegral v :: Int64) `shiftR` amt)
               else let i = fromIntegral v :: Int32
                    in fromIntegral (fromIntegral (i `shiftR` amt) :: Word32)
           ROR ->
             let a = amt `mod` width
             in ((v `shiftR` a) .|. (v `shiftL` (width - a))) .&. mask
           RRX -> v `shiftR` 1

execAddSub :: A64Core -> Memory -> Bool -> Bool -> Bool -> Bool -> Int -> Int
           -> A64Operand -> (A64Core, Memory, HaltReason)
execAddSub cpu mem sf sub s spN rn rd op2 =
  let a = truncateX sf $ if spN then getAddrBase cpu rn else getX cpu rn
      b = evalOp sf cpu op2
      (res, c, v) = if sub then subFlags sf a b else addFlags sf a b
      n = if sf then testBit res 63 else testBit res 31
      z = res == 0
      cpuF = if s then setNZCV64 n z c v cpu else cpu
      cpuW = if spN && not s && rd == 31
               then setAddrBase cpuF rd res
               else setXd sf cpuF rd res
  in (cpuW, mem, Running)

addFlags :: Bool -> Word64 -> Word64 -> (Word64, Bool, Bool)
addFlags sf a b =
  let a'    = truncateX sf a
      b'    = truncateX sf b
      width = if sf then 64 else 32 :: Int
      limit = 1 `shiftL` width :: Integer
      s     = toInteger a' + toInteger b'
      res   = fromInteger (s .&. (limit - 1)) :: Word64
      carry = s >= limit
      sign  = width - 1
      ov    = (testBit a' sign == testBit b' sign) && (testBit a' sign /= testBit res sign)
  in (res, carry, ov)

subFlags :: Bool -> Word64 -> Word64 -> (Word64, Bool, Bool)
subFlags sf a b =
  let a'    = truncateX sf a
      b'    = truncateX sf b
      width = if sf then 64 else 32 :: Int
      limit = 1 `shiftL` width :: Integer
      s     = toInteger a' - toInteger b'
      res   = fromInteger (s .&. (limit - 1)) :: Word64
      carry = a' >= b'
      sign  = width - 1
      ov    = (testBit a' sign /= testBit b' sign) && (testBit a' sign /= testBit res sign)
  in (res, carry, ov)

execLogic :: A64Core -> Memory -> Bool -> AluOp -> Bool -> Int -> Int
          -> A64Operand -> (A64Core, Memory, HaltReason)
execLogic cpu mem sf op s rn rd op2 =
  let a = getXn sf cpu rn
      b = evalOp sf cpu op2
      res0 = case op of
        AND -> a .&. b
        BIC -> a .&. complement b
        ORR -> a .|. b
        EOR -> a `xor` b
        MVN -> complement b
        _   -> a .|. b
      res = truncateX sf res0
      n = if sf then testBit res 63 else testBit res 31
      cpuF = if s then setNZCV64 n (res == 0) (nzC cpu) (nzV cpu) cpu else cpu
  in (setXd sf cpuF rd res, mem, Running)

execMovWide :: A64Core -> A64MoveK -> Bool -> Int -> Int -> Word16 -> A64Core
execMovWide cpu k sf rd hw imm =
  let shamt = hw * 16
      chunk = fromIntegral imm `shiftL` shamt :: Word64
      old   = getX cpu rd
      res0  = case k of
        Movz -> chunk
        Movn -> complement chunk
        Movk -> (old .&. complement (0xFFFF `shiftL` shamt)) .|. chunk
      res = truncateX sf res0
  in setXd sf cpu rd res

execShiftVar :: A64Core -> Bool -> ShiftKind -> Int -> Int -> Int -> A64Core
execShiftVar cpu sf sh rd rn rm =
  let val = getXn sf cpu rn
      amt = fromIntegral (getXn sf cpu rm .&. if sf then 0x3F else 0x1F) :: Int
      width = if sf then 64 else 32
      res = truncateX sf (shift64 val sh amt width)
  in setXd sf cpu rd res

execMadd :: A64Core -> Bool -> Int -> Int -> Int -> Int -> A64Core
execMadd cpu sf rd rn rm ra =
  let a = getXn sf cpu rn
      b = getXn sf cpu rm
      c = getXn sf cpu ra
      prod = a * b  -- Haskell Word64 wraps; for sf=0 we truncate after add
      res  = truncateX sf (prod + c)
  in setXd sf cpu rd res

execBranch :: A64Core -> Memory -> Bool -> Int32 -> (A64Core, Memory, HaltReason)
execBranch cpu mem link off =
  let here = instrPC cpu
      target = here + fromIntegral (off `shiftL` 2)
      cpu' = if link then setX cpu 30 (pc cpu) else cpu
  in (cpu' { pc = target }, mem, Running)

execLdSt :: A64Core -> Memory -> Bool -> MemSize -> Int -> Int -> Word32
         -> (A64Core, Memory, HaltReason)
execLdSt cpu mem load sz rn rt off =
  let base = getAddrBase cpu rn
      addr = fromIntegral (base + fromIntegral off) :: Address
      sf   = sz == SzDWord
  in if load
       then let val = case sz of
                  SzByte  -> fromIntegral (read8 mem addr)
                  SzHalf  -> fromIntegral (read16 mem addr)
                  SzWord  -> fromIntegral (read32 mem addr)
                  SzDWord -> read64 mem addr
                  _       -> fromIntegral (read32 mem addr)
                cpu' = setXd sf cpu rt val
            in (cpu', mem, Running)
       else let src = getXn sf cpu rt
                mem' = case sz of
                  SzByte  -> write8 mem addr (fromIntegral src)
                  SzHalf  -> write16 mem addr (fromIntegral src)
                  SzWord  -> write32 mem addr (fromIntegral src)
                  SzDWord -> write64 mem addr src
                  _       -> write32 mem addr (fromIntegral src)
            in (cpu, mem', Running)
