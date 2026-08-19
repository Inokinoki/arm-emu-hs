# Revision history for arm-emulator

## 0.3.0.0 -- 2026-08-19

* AArch64 (A64) integer subset: 64-bit GPRs (X0–X30, SP, PC, NZCV),
  MOVZ/MOVN/MOVK, ADD/SUB (imm and shifted register) with flags,
  logical ops, variable shifts, MADD/MUL, B/BL/B.cond/BR/BLR/RET,
  CBZ/CBNZ, LDR/STR (W/X unsigned offset), and SVC.
* Separate A64 core (not selected by CPSR.T). CLI `--a64-demo` sums
  1..10 into x0; `--a64` loads a raw little-endian A64 image.

## 0.2.0.0 -- 2026-08-19

* Working fetch–decode–execute core for ARM (A32) and Thumb (T16).
* Shared instruction IR; Thumb encodings lower into the ARM-like IR.
* ARMv4T and ARMv5TE profiles, BX/BLX interworking, banked registers.
* CLI demos, register dump, instruction trace, and a test suite.

## 0.1.0.0 -- 2022-01-02

* First version. Decoder placeholders for ARM and Thumb.
