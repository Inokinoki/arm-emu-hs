-- | Built-in demonstration programs.
module Program
  ( armSumDemo
  , thumbSumDemo
  , interworkDemo
  , a64SumDemo
  ) where

import Data.Word
import Encode
import Types

-- | Sum 1..10 in ARM state; result in r0, exits via SWI 0.
armSumDemo :: [Word8]
armSumDemo = wordsToBytes
  [ armAluImm AL_ MOV False 0 0 0
  , armAluImm AL_ MOV False 0 1 10
  , armAluReg AL_ ADD False 0 0 1
  , armAluImm AL_ SUB False 1 1 1
  , armAluImm AL_ CMP True  1 0 0
  , armBranch NE_ False (-5)
  , armSwi AL_ 0
  ]

-- | Same algorithm in Thumb state.
thumbSumDemo :: [Word8]
thumbSumDemo = halfsToBytes
  [ thumbMovImm 0 0
  , thumbMovImm 1 10
  , thumbAddReg 0 0 1
  , thumbSubImm 1 1
  , thumbCmpImm 1 0
  , thumbBCond NE_ (-5)
  , thumbSwi 0
  ]

-- | ARM program that BX'es into a Thumb add and SWI.
interworkDemo :: [Word8]
interworkDemo =
  let arm = wordsToBytes
        [ armAluImm AL_ MOV False 0 0 20
        , armAluImm AL_ MOV False 0 1 0x0D
        , armBx AL_ 1
        ]
      thumb = halfsToBytes
        [ thumbAddImm 0 22
        , thumbSwi 0
        ]
  in arm ++ thumb

-- | Sum 1..10 in A64; result in x0, exits via SVC 0.
a64SumDemo :: [Word8]
a64SumDemo = wordsToBytes
  [ a64Movz True 0 0 0            -- mov x0, #0
  , a64Movz True 1 0 10           -- mov x1, #10
  , a64AddReg True 0 0 1          -- add x0, x0, x1
  , a64SubImm True 1 1 1          -- sub x1, x1, #1
  , a64SubsImm True 31 1 0        -- cmp x1, #0
  , a64BCond NE_ (-3)             -- b.ne loop
  , a64Svc 0
  ]
