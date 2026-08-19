{-# LANGUAGE StrictData #-}

-- | AArch64 (A64) integer register file and PSTATE.NZCV.
module A64.Core
  ( A64Core(..)
  , resetA64
  , getX
  , setX
  , getXn
  , setXd
  , getAddrBase
  , setAddrBase
  , a64CondHolds
  , setNZCV64
  , instrPC
  , truncateX
  ) where

import Data.Bits
import Data.Word
import Types

data A64Core = A64Core
  { xs   :: [Word64]  -- ^ X0–X30
  , sp   :: Word64
  , pc   :: Word64    -- ^ address of the *next* instruction after fetch
  , nzN  :: Bool
  , nzZ  :: Bool
  , nzC  :: Bool
  , nzV  :: Bool
  } deriving (Eq, Show)

resetA64 :: A64Core
resetA64 = A64Core
  { xs  = replicate 31 0
  , sp  = 0
  , pc  = 0
  , nzN = False
  , nzZ = False
  , nzC = False
  , nzV = False
  }

setAt :: Int -> a -> [a] -> [a]
setAt i x xs0 =
  case splitAt i xs0 of
    (pre, _:post) -> pre ++ x : post
    _             -> error "A64.Core.setAt: index out of range"

-- | Read Xn.  Register 31 is XZR (always 0).
getX :: A64Core -> Int -> Word64
getX cpu n
  | n == 31   = 0
  | otherwise = xs cpu !! n

-- | Write Xd.  Register 31 is XZR (write ignored).
setX :: A64Core -> Int -> Word64 -> A64Core
setX cpu n v
  | n == 31   = cpu
  | otherwise = cpu { xs = setAt n v (xs cpu) }

-- | Read Xn or W n (zero-extended).  Register 31 is XZR.
getXn :: Bool -> A64Core -> Int -> Word64
getXn sf cpu n = truncateX sf (getX cpu n)

setXd :: Bool -> A64Core -> Int -> Word64 -> A64Core
setXd sf cpu n v = setX cpu n (truncateX sf v)

-- | Base register for addressing: 31 is SP, not XZR.
getAddrBase :: A64Core -> Int -> Word64
getAddrBase cpu n
  | n == 31   = sp cpu
  | otherwise = getX cpu n

setAddrBase :: A64Core -> Int -> Word64 -> A64Core
setAddrBase cpu n v
  | n == 31   = cpu { sp = v }
  | otherwise = setX cpu n v

-- | Width truncation: W registers are 32-bit, zero-extended into X.
truncateX :: Bool -> Word64 -> Word64
truncateX True  v = v
truncateX False v = v .&. 0xFFFFFFFF

-- | Address of the instruction currently executing (PC was already advanced).
instrPC :: A64Core -> Word64
instrPC cpu = pc cpu - 4

setNZCV64 :: Bool -> Bool -> Bool -> Bool -> A64Core -> A64Core
setNZCV64 n z c v cpu = cpu { nzN = n, nzZ = z, nzC = c, nzV = v }

-- | A64 B.cond: encodings 1110 and 1111 both mean \"always\".
a64CondHolds :: A64Core -> Condition -> Bool
a64CondHolds cpu cond =
  let n = nzN cpu
      z = nzZ cpu
      c = nzC cpu
      v = nzV cpu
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
    NV_ -> True
