{-# LANGUAGE StrictData #-}

-- | Fetch / decode / execute loop over AArch32 or AArch64.
module Machine
  ( Machine(..)
  , bootMachine
  , bootA64
  , fetch
  , step
  , stepTrace
  , run
  , dumpRegs
  ) where

import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Word

import A64.Core
import A64.Execute
import A64.Instr (A64Instr(..))
import Address
import Core
import Execute
import Instruction
import InstructionSet.Decode
import Memory
import Types

data Machine = MakeMachine
  { cpu     :: Core
  , cpu64   :: Maybe A64Core
  , memory  :: Memory
  , profile :: ArchProfile
  , halt    :: HaltReason
  , cycles  :: Int
  } deriving (Eq, Show)

-- | Construct an AArch32 machine, load a little-endian image at 0, and set PC/SP.
bootMachine :: ArchProfile -> Isa -> Address -> Address -> [Word8] -> Machine
bootMachine prof isa entry stackPtr image =
  case isa of
    A64Isa -> bootA64 (fromIntegral entry) (fromIntegral stackPtr) image
    _ ->
      let cpu0 = setIsa isa (setReg (setReg resetCore 13 stackPtr) 15 entry)
          mem0 = loadBytes emptyMemory 0 image
      in MakeMachine cpu0 Nothing mem0 prof Running 0

-- | Construct an AArch64 machine.
bootA64 :: Word64 -> Word64 -> [Word8] -> Machine
bootA64 entry stack image =
  let c64  = resetA64 { pc = entry, sp = stack }
      mem0 = loadBytes emptyMemory 0 image
  in MakeMachine resetCore (Just c64) mem0 AArch64 Running 0

fetch :: Machine -> (Encoded, Machine)
fetch m =
  case cpu64 m of
    Just a64 ->
      let addr = fromIntegral (pc a64)
          w    = read32 (memory m) addr
          a64' = a64 { pc = pc a64 + 4 }
      in (EncodedA64 w, m { cpu64 = Just a64' })
    Nothing ->
      let c  = cpu m
          pc32 = getReg c 15
      in if inThumb c
           then let w = read16 (memory m) pc32
                    c' = setReg c 15 (pc32 + 2)
                in (EncodedThumb w, m { cpu = c' })
           else let w = read32 (memory m) pc32
                    c' = setReg c 15 (pc32 + 4)
                in (EncodedARM w, m { cpu = c' })

step :: Machine -> Machine
step m
  | halt m /= Running = m
  | Just a64 <- cpu64 m =
      let (enc, m1) = fetch m
          ins = case enc of
                  EncodedA64 w -> decodeA64 w
                  _            -> A64Udf 0
          (c64, mem', why) = execA64 a64' (memory m1) ins
          a64' = fromMaybe a64 (cpu64 m1)
      in m1 { cpu64 = Just c64, memory = mem', halt = why, cycles = cycles m1 + 1 }
  | otherwise =
      let (enc, m1) = fetch m
          ins       = decodeEncoded enc
          (c', mem', why) = stepInstruction (profile m1) (cpu m1) (memory m1) ins
      in m1 { cpu = c', memory = mem', halt = why, cycles = cycles m1 + 1 }

stepTrace :: Machine -> (Encoded, Instruction, Machine)
stepTrace m
  | halt m /= Running = (EncodedARM 0, IUndefined 0, m)
  | otherwise =
      let (enc, m1) = fetch m
          ins       = decodeEncoded enc
          m2        = case (cpu64 m1, enc) of
            (Just a64, EncodedA64 w) ->
              let (c64, mem', why) = execA64 a64 (memory m1) (decodeA64 w)
              in m1 { cpu64 = Just c64, memory = mem', halt = why, cycles = cycles m1 + 1 }
            _ ->
              let (c', mem', why) = stepInstruction (profile m1) (cpu m1) (memory m1) ins
              in m1 { cpu = c', memory = mem', halt = why, cycles = cycles m1 + 1 }
      in (enc, ins, m2)

run :: Int -> Machine -> Machine
run maxCycles m
  | halt m /= Running     = m
  | cycles m >= maxCycles = m { halt = MaxStepsReached }
  | otherwise             = run maxCycles (step m)

dumpRegs :: Machine -> String
dumpRegs m =
  case cpu64 m of
    Just c64 -> dumpA64 m c64
    Nothing  -> dumpA32 m

dumpA32 :: Machine -> String
dumpA32 m =
  let c = cpu m
      regs = [ "r" ++ show i ++ "=" ++ hex32 (getReg c i) | i <- [0..15] ]
      flags = concat
        [ if getN c then "N" else "n"
        , if getZ c then "Z" else "z"
        , if getC c then "C" else "c"
        , if getV c then "V" else "v"
        , if inThumb c then " T" else " A"
        , " " ++ show (cpuMode c)
        ]
  in intercalate " " regs ++ "  CPSR=" ++ hex32 (getCpsr c) ++ " " ++ flags
     ++ "  halt=" ++ show (halt m) ++ " cycles=" ++ show (cycles m)

dumpA64 :: Machine -> A64Core -> String
dumpA64 m c64 =
  let regs = [ "x" ++ show i ++ "=" ++ hex64 (getX c64 i) | i <- [0..7] ]
      more = [ "x30=" ++ hex64 (getX c64 30)
             , "sp=" ++ hex64 (sp c64)
             , "pc=" ++ hex64 (pc c64)
             ]
      flags = concat
        [ if nzN c64 then "N" else "n"
        , if nzZ c64 then "Z" else "z"
        , if nzC c64 then "C" else "c"
        , if nzV c64 then "V" else "v"
        ]
  in intercalate " " (regs ++ more) ++ "  NZCV=" ++ flags ++ " A64"
     ++ "  halt=" ++ show (halt m) ++ " cycles=" ++ show (cycles m)

hex32 :: Word32 -> String
hex32 w =
  let s = "00000000" ++ showHexN (fromIntegral w)
  in "0x" ++ drop (length s - 8) s

hex64 :: Word64 -> String
hex64 w =
  let s = "0000000000000000" ++ showHexN w
  in "0x" ++ drop (length s - 16) s

showHexN :: Word64 -> String
showHexN = go ""
  where
    digits = "0123456789abcdef"
    go acc n =
      let d = digits !! fromIntegral (n `mod` 16)
          n' = n `div` 16
          acc' = d : acc
      in if n' == 0 then acc' else go acc' n'
