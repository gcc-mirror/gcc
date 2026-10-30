/* { dg-do run { target riscv_xxtvcoder_ok } } */
/* { dg-options "-O3 -std=c99 -fno-vect-cost-model" } */
/* { dg-additional-options "-march=rv32gcv_xxtvcoder -mabi=ilp32d" { target rv32 } } */
/* { dg-additional-options "-march=rv64gcv_xxtvcoder -mabi=lp64d" { target rv64 } } */

#include "unop/abs-run.c"
