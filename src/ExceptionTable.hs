module ExceptionTable
  ( ExceptionVector(..)
  , Exception(..)
  , vectorAddress
  ) where

import Address

-- | Exception vectors, conventionally mapped at 0x00000000.
data ExceptionVector = ExceptionVector
  { reset_handler                :: Address
  , undefinedInstruction_handler :: Address
  , softwareInterrupt_handler    :: Address
  , prefetchAbort_handler        :: Address
  , dataAbort_handler            :: Address
  , irq_handler                  :: Address
  , fiq_handler                  :: Address
  } deriving (Eq, Show)

data Exception
  = Reset_Exception
  | UndefinedInstruction_Exception
  | SoftwareInterrupt_Exception
  | PrefetchAbort_Exception
  | DataAbort_Exception
  | IRQ_Exception
  | FIQ_Exception
  deriving (Show, Eq)

vectorAddress :: Exception -> Address
vectorAddress e = case e of
  Reset_Exception                  -> 0x00
  UndefinedInstruction_Exception   -> 0x04
  SoftwareInterrupt_Exception      -> 0x08
  PrefetchAbort_Exception          -> 0x0C
  DataAbort_Exception              -> 0x10
  IRQ_Exception                    -> 0x18
  FIQ_Exception                    -> 0x1C
