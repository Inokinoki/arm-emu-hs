-- | Self-contained test runner (no extra test libraries).
module Main where

import Data.Word
import System.Exit (exitFailure, exitSuccess)

import A64.Core
import A64.Instr
import Core
import Encode
import Instruction
import InstructionSet.A64.Instruction
import InstructionSet.Decode
import Machine
import Memory
import Program
import Types

type Test = (String, IO Bool)

main :: IO ()
main = do
  results <- mapM runTest tests
  let failed = [ n | (n, False) <- results ]
  if null failed
    then do
      putStrLn $ "All " ++ show (length tests) ++ " tests passed."
      exitSuccess
    else do
      putStrLn $ show (length failed) ++ " failed: " ++ show failed
      exitFailure

runTest :: Test -> IO (String, Bool)
runTest (name, action) = do
  ok <- action
  putStrLn $ (if ok then "ok  " else "FAIL  ") ++ name
  return (name, ok)

tests :: [Test]
tests =
  [ ("decode ARM MOV", testDecodeMov)
  , ("decode ARM ADD", testDecodeAdd)
  , ("decode ARM B", testDecodeB)
  , ("decode ARM BX", testDecodeBx)
  , ("decode Thumb MOV", testDecodeThumbMov)
  , ("ARM mov/add", testArmMovAdd)
  , ("ARM flags NZ", testArmFlags)
  , ("ARM CMP/BNE loop", testArmSum)
  , ("ARM shifts", testArmShift)
  , ("ARM LDR/STR", testArmLdrStr)
  , ("ARM LDRB", testArmLdrb)
  , ("ARM LDM/STM", testArmLdmStm)
  , ("ARM MUL/MLA", testArmMul)
  , ("ARM BL", testArmBl)
  , ("ARM SWP", testArmSwp)
  , ("ARM CLZ", testArmClz)
  , ("Thumb sum 1..10", testThumbSum)
  , ("Thumb ALU AND", testThumbAnd)
  , ("Thumb LDR/STR", testThumbLdrStr)
  , ("Thumb PUSH/POP", testThumbPushPop)
  , ("Thumb BL", testThumbBl)
  , ("ARM to Thumb BX", testInterwork)
  , ("condition EQ", testCondEq)
  , ("decode A64 MOVZ", testDecodeA64Movz)
  , ("decode A64 B.EQ", testDecodeA64Beq)
  , ("A64 mov/add", testA64MovAdd)
  , ("A64 64-bit add", testA64WideAdd)
  , ("A64 CMP/B.NE loop", testA64Sum)
  , ("A64 LDR/STR", testA64LdrStr)
  , ("A64 MUL", testA64Mul)
  , ("A64 BL/RET", testA64Bl)
  , ("A64 B.EQ", testA64Beq)
  , ("A64 CBZ", testA64Cbz)
  ]

runArm :: [Word32] -> Machine
runArm ws = run 10000 (bootMachine ARMv5TE ArmIsa 0 0x10000 (wordsToBytes ws))

runThumb :: [Word16] -> Machine
runThumb hs = run 10000 (bootMachine ARMv5TE ThumbIsa 0 0x10000 (halfsToBytes hs))

r :: Machine -> Int -> Word32
r m n = getReg (cpu m) n

testDecodeMov :: IO Bool
testDecodeMov = do
  let w = armAluImm AL_ MOV False 0 3 0x2A
      i = decodeARM w
  return $ case i of
    IAlu AL_ MOV False 0 3 (OpImm 0x2A _) -> True
    _ -> False

testDecodeAdd :: IO Bool
testDecodeAdd = do
  let w = armAluReg AL_ ADD True 1 2 3
  return $ case decodeARM w of
    IAlu AL_ ADD True 1 2 (OpRegImm 3 LSL 0) -> True
    _ -> False

testDecodeB :: IO Bool
testDecodeB = do
  let w = armBranch EQ_ True (-4)
  return $ case decodeARM w of
    IBranch EQ_ True off -> off == -4
    _ -> False

testDecodeBx :: IO Bool
testDecodeBx = do
  let w = armBx AL_ 7
  return $ case decodeARM w of
    IBx AL_ 7 -> True
    _ -> False

testDecodeThumbMov :: IO Bool
testDecodeThumbMov = do
  let h = thumbMovImm 3 0x11
  return $ case decodeThumb h of
    IAlu AL_ MOV True 0 3 (OpImm 0x11 _) -> True
    _ -> False

testArmMovAdd :: IO Bool
testArmMovAdd = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 0 5
        , armAluImm AL_ ADD False 0 1 7
        , armSwi AL_ 0
        ]
  return $ r m 0 == 5 && r m 1 == 12 && halt m == HaltedSwi 0

testArmFlags :: IO Bool
testArmFlags = do
  let m = runArm
        [ armAluImm AL_ MOV True 0 0 0
        , armSwi AL_ 0
        ]
  return $ getZ (cpu m) && not (getN (cpu m))

testArmSum :: IO Bool
testArmSum = do
  let m = run 10000 (bootMachine ARMv5TE ArmIsa 0 0x10000 armSumDemo)
  return $ r m 0 == 55 && r m 1 == 0 && halt m == HaltedSwi 0

testArmShift :: IO Bool
testArmShift = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 0 1
        , armAluRegShift AL_ MOV False 0 1 0 LSL 8
        , armSwi AL_ 0
        ]
  return $ r m 1 == 0x100

testArmLdrStr :: IO Bool
testArmLdrStr = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 0 0xAB
        , armAluImm AL_ MOV False 0 1 0x80
        , armLdrStrImm AL_ False True True False False 1 0 0
        , armAluImm AL_ MOV False 0 2 0
        , armLdrStrImm AL_ True True True False False 1 2 0
        , armSwi AL_ 0
        ]
  return $ r m 2 == 0xAB

testArmLdrb :: IO Bool
testArmLdrb = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 0 0xFF
        , armAluImm AL_ MOV False 0 1 0x40
        , armLdrStrImm AL_ False True True True False 1 0 0
        , armLdrStrImm AL_ True True True True False 1 2 0
        , armSwi AL_ 0
        ]
  return $ r m 2 == 0xFF

testArmLdmStm :: IO Bool
testArmLdmStm = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 0 1
        , armAluImm AL_ MOV False 0 1 2
        , armAluImm AL_ MOV False 0 13 0x80
        , armLdmStm AL_ True False False True False 13 0x0003
        , armAluImm AL_ MOV False 0 0 0
        , armAluImm AL_ MOV False 0 1 0
        , armLdmStm AL_ False True False True True 13 0x0003
        , armSwi AL_ 0
        ]
  return $ r m 0 == 1 && r m 1 == 2 && r m 13 == 0x80

testArmMul :: IO Bool
testArmMul = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 1 6
        , armAluImm AL_ MOV False 0 2 7
        , armMul AL_ False 0 1 2
        , armAluImm AL_ MOV False 0 3 1
        , armMla AL_ False 4 3 1 2
        , armSwi AL_ 0
        ]
  return $ r m 0 == 42 && r m 4 == 43

testArmBl :: IO Bool
testArmBl = do
  let m = runArm
        [ armBranch AL_ True 0
        , armSwi AL_ 0
        , armAluImm AL_ MOV False 0 0 9
        , armAluReg AL_ MOV False 0 15 14
        ]
  return $ r m 0 == 9 && halt m == HaltedSwi 0

testArmSwp :: IO Bool
testArmSwp = do
  let m0 = bootMachine ARMv5TE ArmIsa 0 0x10000 $ wordsToBytes
        [ armAluImm AL_ MOV False 0 1 0x40
        , armAluImm AL_ MOV False 0 2 0x11
        , armSwp AL_ False 0 1 2
        , armSwi AL_ 0
        ]
      mem = write32 (memory m0) 0x40 0x99
      m = run 10000 m0 { memory = mem }
  return $ r m 0 == 0x99 && read32 (memory m) 0x40 == 0x11

testArmClz :: IO Bool
testArmClz = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 1 1
        , armAluRegShift AL_ MOV False 0 1 1 LSL 8
        , armClz AL_ 0 1
        , armSwi AL_ 0
        ]
  return $ r m 0 == 23

testThumbSum :: IO Bool
testThumbSum = do
  let m = run 10000 (bootMachine ARMv5TE ThumbIsa 0 0x10000 thumbSumDemo)
  return $ r m 0 == 55 && halt m == HaltedSwi 0

testThumbAnd :: IO Bool
testThumbAnd = do
  let m = runThumb
        [ thumbMovImm 0 0x0F
        , thumbMovImm 1 0x33
        , thumbAlu 0 0 1
        , thumbSwi 0
        ]
  return $ r m 0 == 0x03

testThumbLdrStr :: IO Bool
testThumbLdrStr = do
  let m = runThumb
        [ thumbMovImm 0 0x5A
        , thumbMovImm 1 0x80
        , thumbLdrStrImm False False 1 0 0
        , thumbMovImm 2 0
        , thumbLdrStrImm False True 1 2 0
        , thumbSwi 0
        ]
  return $ r m 2 == 0x5A

testThumbPushPop :: IO Bool
testThumbPushPop = do
  let m = runThumb
        [ thumbMovImm 0 3
        , thumbMovImm 1 4
        , thumbPush False 0x03
        , thumbMovImm 0 0
        , thumbMovImm 1 0
        , thumbPop False 0x03
        , thumbSwi 0
        ]
  return $ r m 0 == 3 && r m 1 == 4 && r m 13 == 0x10000

testThumbBl :: IO Bool
testThumbBl = do
  let (hi, lo) = thumbBl 2
      m = runThumb
        [ hi, lo
        , thumbSwi 0
        , thumbMovImm 0 6
        , thumbBx 14
        ]
  return $ r m 0 == 6 && halt m == HaltedSwi 0 && inThumb (cpu m)

testInterwork :: IO Bool
testInterwork = do
  let m = run 10000 (bootMachine ARMv5TE ArmIsa 0 0x10000 interworkDemo)
  return $ r m 0 == 42 && inThumb (cpu m) && halt m == HaltedSwi 0

testCondEq :: IO Bool
testCondEq = do
  let m = runArm
        [ armAluImm AL_ MOV False 0 0 1
        , armAluImm AL_ CMP True 0 0 1
        , armAluImm EQ_ MOV False 0 1 9
        , armAluImm NE_ MOV False 0 2 7
        , armSwi AL_ 0
        ]
  return $ r m 1 == 9 && r m 2 == 0

runA64 :: [Word32] -> Machine
runA64 ws = run 10000 (bootA64 0 0x10000 (wordsToBytes ws))

xreg :: Machine -> Int -> Word64
xreg m n =
  case cpu64 m of
    Just c  -> getX c n
    Nothing -> 0

testDecodeA64Movz :: IO Bool
testDecodeA64Movz = do
  let w = a64Movz True 3 0 0x2A
  return $ case decodeA64 w of
    A64MovWide Movz True 3 0 0x2A -> True
    _ -> False

testDecodeA64Beq :: IO Bool
testDecodeA64Beq = do
  let w = a64BCond EQ_ 3
  return $ case decodeA64 w of
    A64BCond EQ_ 3 -> True
    _ -> False

testA64MovAdd :: IO Bool
testA64MovAdd = do
  let m = runA64
        [ a64Movz True 0 0 5
        , a64AddImm True 1 0 7
        , a64Svc 0
        ]
  return $ xreg m 0 == 5 && xreg m 1 == 12 && halt m == HaltedSwi 0

testA64WideAdd :: IO Bool
testA64WideAdd = do
  let m = runA64
        [ a64Movz True 0 0 0xFFFF
        , a64Movk True 0 1 0xFFFF
        , a64AddImm True 0 0 1
        , a64Svc 0
        ]
  return $ xreg m 0 == 0x100000000

testA64Sum :: IO Bool
testA64Sum = do
  let m = run 10000 (bootA64 0 0x10000 a64SumDemo)
  return $ xreg m 0 == 55 && xreg m 1 == 0 && halt m == HaltedSwi 0

testA64LdrStr :: IO Bool
testA64LdrStr = do
  let m = runA64
        [ a64Movz True 0 0 0xAB
        , a64Movz True 1 0 0x80
        , a64StrOff True 0 1 0
        , a64Movz True 2 0 0
        , a64LdrOff True 2 1 0
        , a64Svc 0
        ]
  return $ xreg m 2 == 0xAB

testA64Mul :: IO Bool
testA64Mul = do
  let m = runA64
        [ a64Movz True 1 0 6
        , a64Movz True 2 0 7
        , a64Mul True 0 1 2
        , a64Svc 0
        ]
  return $ xreg m 0 == 42

testA64Bl :: IO Bool
testA64Bl = do
  let m = runA64
        [ a64Bl 2
        , a64Svc 0
        , a64Movz True 0 0 9
        , a64Ret 30
        ]
  return $ xreg m 0 == 9 && halt m == HaltedSwi 0

-- CMP X0, #1 then B.EQ over the fail path.
-- Layout: 0 MOVZ, 4 SUBS, 8 B.EQ, 12 MOVZ, 16 SVC 1, 20 MOVZ, 24 SVC 0
-- B.EQ at 8 with imm19=3 lands at 8 + 3*4 = 20.
testA64Beq :: IO Bool
testA64Beq = do
  let m = runA64
        [ a64Movz True 0 0 1
        , a64SubsImm True 31 0 1
        , a64BCond EQ_ 3
        , a64Movz True 1 0 7
        , a64Svc 1
        , a64Movz True 1 0 9
        , a64Svc 0
        ]
  return $ xreg m 1 == 9 && halt m == HaltedSwi 0

-- CBZ X0 skips the fail path when X0 is zero.
-- Layout: 0 MOVZ, 4 CBZ, 8 MOVZ, 12 SVC 1, 16 MOVZ, 20 SVC 0
testA64Cbz :: IO Bool
testA64Cbz = do
  let m = runA64
        [ a64Movz True 0 0 0
        , a64Cbz True False 0 3
        , a64Movz True 1 0 7
        , a64Svc 1
        , a64Movz True 1 0 9
        , a64Svc 0
        ]
  return $ xreg m 1 == 9 && halt m == HaltedSwi 0
