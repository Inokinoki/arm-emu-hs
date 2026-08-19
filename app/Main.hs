module Main where

import Control.Exception (evaluate)
import Data.Char (toLower)
import Data.Word
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (IOMode(..), hFileSize, hGetContents, hPutStrLn, stderr, withBinaryFile)

import Address
import A64.Core (pc)
import Core (getReg)
import Instruction
import Machine
import Numeric (readHex)
import Program
import Types

usage :: String
usage = unlines
  [ "ARM emulator (A32, Thumb, and A64)"
  , ""
  , "Usage: arm-emulator [options] [image.bin]"
  , ""
  , "Options:"
  , "  --demo           Run the built-in ARM sum 1..10 program (default)"
  , "  --thumb-demo     Run the same algorithm in Thumb"
  , "  --a64-demo       Run the same algorithm in A64 (AArch64)"
  , "  --interwork      Run an ARM to Thumb BX demonstration"
  , "  --thumb          Start in Thumb state (for a raw A32 image)"
  , "  --a64            Start in A64 state (for a raw AArch64 image)"
  , "  --v4t            ARMv4T profile (ARM7TDMI)"
  , "  --v5te           ARMv5TE profile (default for A32; BLX/CLZ + interworking)"
  , "  --entry HEX      Entry address (default 0)"
  , "  --sp HEX         Initial SP (default 0x10000)"
  , "  --steps N        Maximum instructions (default 100000)"
  , "  --trace          Print each instruction"
  , "  --dump           Dump registers at the end"
  , "  -h, --help       Show this help"
  ]

main :: IO ()
main = do
  args <- getArgs
  case parseArgs defaultOpts args of
    Left err -> hPutStrLn stderr err >> hPutStrLn stderr usage >> exitFailure
    Right opts
      | helpFlag opts -> putStrLn usage
      | otherwise     -> runOpts opts

data Opts = Opts
  { helpFlag   :: Bool
  , demo       :: Demo
  , startThumb :: Bool
  , startA64   :: Bool
  , prof       :: ArchProfile
  , entry      :: Address
  , sp         :: Address
  , maxSteps   :: Int
  , traceOn    :: Bool
  , dumpOn     :: Bool
  , imagePath  :: Maybe FilePath
  }

data Demo = NoDemo | ArmDemo | ThumbDemo | InterworkDemo | A64Demo
  deriving Eq

defaultOpts :: Opts
defaultOpts = Opts False NoDemo False False ARMv5TE 0 0x10000 100000 False False Nothing

parseArgs :: Opts -> [String] -> Either String Opts
parseArgs o []              = Right o
parseArgs o ("-h":_)        = Right o { helpFlag = True }
parseArgs o ("--help":_)    = Right o { helpFlag = True }
parseArgs o ("--demo":xs)   = parseArgs o { demo = ArmDemo, dumpOn = True } xs
parseArgs o ("--thumb-demo":xs) = parseArgs o { demo = ThumbDemo, dumpOn = True } xs
parseArgs o ("--a64-demo":xs)   = parseArgs o { demo = A64Demo, dumpOn = True } xs
parseArgs o ("--interwork":xs)  = parseArgs o { demo = InterworkDemo, dumpOn = True } xs
parseArgs o ("--thumb":xs)  = parseArgs o { startThumb = True } xs
parseArgs o ("--a64":xs)    = parseArgs o { startA64 = True } xs
parseArgs o ("--v4t":xs)    = parseArgs o { prof = ARMv4T } xs
parseArgs o ("--v5te":xs)   = parseArgs o { prof = ARMv5TE } xs
parseArgs o ("--trace":xs)  = parseArgs o { traceOn = True } xs
parseArgs o ("--dump":xs)   = parseArgs o { dumpOn = True } xs
parseArgs o ("--entry":n:xs) = parseHex n >>= \v -> parseArgs o { entry = v } xs
parseArgs o ("--sp":n:xs)    = parseHex n >>= \v -> parseArgs o { sp = v } xs
parseArgs o ("--steps":n:xs) =
  case reads n of
    [(v, "")] -> parseArgs o { maxSteps = v } xs
    _         -> Left $ "bad --steps: " ++ n
parseArgs _ (('-':_):_) = Left "unknown option"
parseArgs o (path:xs)   = parseArgs o { imagePath = Just path } xs

parseHex :: String -> Either String Word32
parseHex s =
  let t = if take 2 (map toLower s) == "0x" then drop 2 s else s
  in case readHex t of
       [(v, "")] -> Right v
       _         -> Left $ "bad hex: " ++ s

runOpts :: Opts -> IO ()
runOpts opts = do
  (isa, img) <- loadImage opts
  let m0 = bootMachine (prof opts) isa (entry opts) (sp opts) img
  m1 <- if traceOn opts then runTraced (maxSteps opts) m0
                        else return (run (maxSteps opts) m0)
  let shouldDump = dumpOn opts || demo opts /= NoDemo || imagePath opts == Nothing
  if shouldDump then putStrLn (dumpRegs m1) else return ()
  case halt m1 of
    HaltedSwi n            -> putStrLn $ "halted: SWI #" ++ show n
    UndefinedInstruction w -> putStrLn $ "undefined instruction: " ++ show w
    MaxStepsReached        -> putStrLn "stopped: max steps reached"
    Running                -> return ()

loadImage :: Opts -> IO (Isa, [Word8])
loadImage opts = case (demo opts, imagePath opts) of
  (ArmDemo, _)       -> return (ArmIsa, armSumDemo)
  (ThumbDemo, _)     -> return (ThumbIsa, thumbSumDemo)
  (A64Demo, _)       -> return (A64Isa, a64SumDemo)
  (InterworkDemo, _) -> return (ArmIsa, interworkDemo)
  (NoDemo, Nothing)  -> return (ArmIsa, armSumDemo)
  (NoDemo, Just path) -> do
    bytes <- readFileBytes path
    let isa | startA64 opts   = A64Isa
            | startThumb opts = ThumbIsa
            | otherwise       = ArmIsa
    return (isa, bytes)

readFileBytes :: FilePath -> IO [Word8]
readFileBytes path =
  withBinaryFile path ReadMode $ \h -> do
    _ <- hFileSize h
    s <- hGetContents h
    _ <- evaluate (length s)
    return (map (fromIntegral . fromEnum) s)

runTraced :: Int -> Machine -> IO Machine
runTraced maxCycles m
  | halt m /= Running = return m
  | cycles m >= maxCycles = return m { halt = MaxStepsReached }
  | otherwise = do
      let pcNow = case cpu64 m of
                    Just c64 -> fromIntegral (pc c64) :: Word32
                    Nothing  -> getReg (cpu m) 15
          (_, ins, m') = stepTrace m
      putStrLn $ hex8 pcNow ++ "  " ++ prettyInstruction ins
      runTraced maxCycles m'

hex8 :: Word32 -> String
hex8 w =
  let digits = "0123456789abcdef"
      go acc n =
        let d = digits !! fromIntegral (n `mod` 16)
            n' = n `div` 16
            acc' = d : acc
        in if n' == 0 then acc' else go acc' n
      s = go "" w
      pad = replicate (8 - length s) '0'
  in "0x" ++ pad ++ s
