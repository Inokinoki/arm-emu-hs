# ARM emulator in Haskell

A functional **ARM7-family** emulator that implements two instruction sets on
one core:

| Instruction set | Width | When it runs |
| --- | --- | --- |
| **ARM (A32)** | 32-bit | CPSR.T = 0 |
| **Thumb (T16)** | 16-bit | CPSR.T = 1 |

The T bit is switched by `BX` / `BLX` (and, under the ARMv5TE profile, by
loads that write R15).  That is the usual ARM/Thumb interworking model.

Architectural profiles:

- **ARMv4T** — ARM7TDMI-style: ARM + Thumb, `BX`, banked registers
- **ARMv5TE** (default) — adds `BLX`, `CLZ`, and interworking on loads to PC

## Build

```bash
cabal build
cabal test
```

## Run

```bash
cabal run arm-emulator -- --demo          # ARM: sum 1..10, result in r0 (55)
cabal run arm-emulator -- --thumb-demo    # same program in Thumb
cabal run arm-emulator -- --interwork     # ARM BX into Thumb
cabal run arm-emulator -- --trace --demo
cabal run arm-emulator -- image.bin       # little-endian raw image at address 0
```

A guest `SWI` stops the emulator.  Registers are dumped on exit.

## What is implemented

**ARM data processing:** AND, EOR, SUB, RSB, ADD, ADC, SBC, RSC, TST, TEQ,
CMP, CMN, ORR, MOV, BIC, MVN with immediate, immediate-shift, and
register-shift operands, plus the barrel shifter (LSL/LSR/ASR/ROR/RRX) and
NZCV flags.

**ARM multiply:** MUL, MLA, UMULL, UMLAL, SMULL, SMLAL.

**ARM control:** B, BL, BX, BLX (reg/imm), SWI, MRS/MSR, CLZ.

**ARM memory:** LDR/STR (word/byte, imm/reg offset, pre/post index),
LDRH/STRH, LDRSB/LDRSH, LDM/STM, SWP/SWPB.

**Thumb:** shifted register, add/sub, mov/cmp/add/sub immediate, ALU,
high-register ops + BX, PC/SP-relative addressing, load/store (reg and imm),
push/pop, LDMIA/STMIA, conditional and unconditional branch, BL, SWI.

## Layout

```
src/Core.hs                              register file, CPSR, banking
src/Memory.hs                            little-endian sparse RAM
src/Instruction.hs                       unified decoded IR
src/InstructionSet/ARM/Instruction.hs    A32 decoder
src/InstructionSet/Thumb/Instruction.hs  T16 decoder (lowers into the same IR)
src/Execute.hs                           shared execute path
src/Machine.hs                           fetch–decode–execute
```

Thumb encodings are decoded into the same IR as ARM, so execute is shared
while the two instruction sets remain independently specified.
