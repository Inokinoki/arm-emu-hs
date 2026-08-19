{-# LANGUAGE StrictData #-}

-- | Fetch / decode / execute loop over an ARM7-family machine.
module Machine
  ( Machine(..)
  , bootMachine
  , fetch
  , step
  , stepTrace
  , run
  , dumpRegs
  ) where

import Data.List (intercalate)
import Data.Word

import Address
import Core
import Execute
import Instruction
import InstructionSet.Decode
import Memory
import Types

data Machine = MakeMachine
  { cpu     :: Core
  , memory  :: Memory
  , profile :: ArchProfile
  , halt    :: HaltReason
  , cycles  :: Int
  } deriving (Eq, Show)

-- | Construct a machine, load a little-endian image at @base@, and set PC/SP.
bootMachine :: ArchProfile -> Isa -> Address -> Address -> [Word8] -> Machine
bootMachine prof isa entry sp image =
  let cpu0 = setIsa isa (setReg (setReg resetCore 13 sp) 15 entry)
      mem0 = loadBytes emptyMemory 0 image
  in MakeMachine cpu0 mem0 prof Running 0

fetch :: Machine -> (Encoded, Machine)
fetch m =
  let c  = cpu m
      pc = getReg c 15
  in if inThumb c
       then let w = read16 (memory m) pc
                c' = setReg c 15 (pc + 2)
            in (EncodedThumb w, m { cpu = c' })
       else let w = read32 (memory m) pc
                c' = setReg c 15 (pc + 4)
            in (EncodedARM w, m { cpu = c' })

-- | Single fetch-decode-execute cycle.
step :: Machine -> Machine
step m
  | halt m /= Running = m
  | otherwise =
      let (enc, m1) = fetch m
          ins       = decodeEncoded enc
          (c', mem', why) = stepInstruction (profile m1) (cpu m1) (memory m1) ins
      in m1 { cpu = c', memory = mem', halt = why, cycles = cycles m1 + 1 }

-- | Like 'step', also returning the encoding and decoded instruction.
stepTrace :: Machine -> (Encoded, Instruction, Machine)
stepTrace m
  | halt m /= Running = (EncodedARM 0, IUndefined 0, m)
  | otherwise =
      let (enc, m1) = fetch m
          ins       = decodeEncoded enc
          (c', mem', why) = stepInstruction (profile m1) (cpu m1) (memory m1) ins
          m2 = m1 { cpu = c', memory = mem', halt = why, cycles = cycles m1 + 1 }
      in (enc, ins, m2)

-- | Run until halt or @maxCycles@ instructions have retired.
run :: Int -> Machine -> Machine
run maxCycles m
  | halt m /= Running     = m
  | cycles m >= maxCycles = m { halt = MaxStepsReached }
  | otherwise             = run maxCycles (step m)

dumpRegs :: Machine -> String
dumpRegs m =
  let c = cpu m
      regs = [ "r" ++ show i ++ "=" ++ hex (getReg c i) | i <- [0..15] ]
      flags = concat
        [ if getN c then "N" else "n"
        , if getZ c then "Z" else "z"
        , if getC c then "C" else "c"
        , if getV c then "V" else "v"
        , if inThumb c then " T" else " A"
        , " " ++ show (cpuMode c)
        ]
  in intercalate " " regs ++ "  CPSR=" ++ hex (getCpsr c) ++ " " ++ flags
     ++ "  halt=" ++ show (halt m) ++ " cycles=" ++ show (cycles m)

hex :: Word32 -> String
hex w =
  let s = "00000000" ++ showHex32 w
  in "0x" ++ drop (length s - 8) s

showHex32 :: Word32 -> String
showHex32 = go ""
  where
    digits = "0123456789abcdef"
    go acc n =
      let d = digits !! fromIntegral (n `mod` 16)
          n' = n `div` 16
          acc' = d : acc
      in if n' == 0 then acc' else go acc' n'
