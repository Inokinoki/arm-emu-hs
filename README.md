# ARM emulator in Haskell

A functional emulator for three ARM instruction sets:

| Instruction set | Width | When it runs |
| --- | --- | --- |
| **ARM (A32)** | 32-bit | AArch32, CPSR.T = 0 |
| **Thumb (T16)** | 16-bit | AArch32, CPSR.T = 1 |
| **A64** | 32-bit encodings, 64-bit GPRs | AArch64 |

A32/Thumb share one ARM7-style core. The T bit is switched by `BX` / `BLX`
(and, under ARMv5TE, by loads that write R15).

A64 uses a separate AArch64 integer core (X0–X30, SP, PC, NZCV). It is a
distinct execution state, not selected by CPSR.T.

Architectural profiles:

- **ARMv4T** — ARM7TDMI-style A32 + Thumb
- **ARMv5TE** (default for A32) — adds `BLX`, `CLZ`, load-to-PC interworking
- **AArch64** — 64-bit A64 integer subset

## Build

```bash
cabal build
cabal test
```

## Run

```bash
cabal run arm-emulator -- --demo          # ARM: sum 1..10, result in r0 (55)
cabal run arm-emulator -- --thumb-demo    # same program in Thumb
cabal run arm-emulator -- --a64-demo      # same program in A64 (x0 = 55)
cabal run arm-emulator -- --interwork     # ARM BX into Thumb
cabal run arm-emulator -- --a64 image.bin # raw little-endian A64 image
cabal run arm-emulator -- --trace --a64-demo
```

A guest `SWI` (A32/Thumb) or `SVC` (A64) stops the emulator.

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

**A64:** MOVZ/MOVN/MOVK, ADD/SUB (imm and shifted register) with flags,
AND/ORR/EOR/BIC (shifted register), LSLV/LSRV/ASRV/RORV, MADD/MUL,
B/BL, B.cond, BR/BLR/RET, CBZ/CBNZ, LDR/STR (W/X unsigned offset), SVC.

## Layout

```
src/Core.hs                              AArch32 register file, CPSR, banking
src/A64/Core.hs                          AArch64 X registers, SP, PC, NZCV
src/Memory.hs                            little-endian sparse RAM
src/Instruction.hs                       decoded IR (A32/Thumb + A64 wrapper)
src/InstructionSet/ARM/Instruction.hs    A32 decoder
src/InstructionSet/Thumb/Instruction.hs  T16 decoder
src/InstructionSet/A64/Instruction.hs    A64 decoder
src/Execute.hs                           A32/Thumb execute
src/A64/Execute.hs                       A64 execute
src/Machine.hs                           fetch–decode–execute
```
