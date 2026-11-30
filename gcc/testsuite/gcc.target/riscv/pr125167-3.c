/* { dg-do compile } */
/* { dg-options "-march=rv64gcb_zicond -mabi=lp64d -fno-ipa-icf" { target { rv64 } } } */
/* { dg-options "-march=rv32gcb_zicond -mabi=ilp32f -fno-ipa-icf" { target { rv32 } } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" } } */

/* K * flag with K of 3, 5 or 9 on a 32-bit comparison: the flag comes from
   a single scc insn and K * flag is one shNadd of the flag with itself.  */

int f1 (int a, int b) { return a < b ? 3 : 0; }
int f2 (int a, int b) { return a < b ? 5 : 0; }
int f3 (int a, int b) { return a < b ? 9 : 0; }

/* { dg-final { scan-assembler-times "\tslt\t" 3 } } */
/* { dg-final { scan-assembler-times "\tsh1add\t" 1 } } */
/* { dg-final { scan-assembler-times "\tsh2add\t" 1 } } */
/* { dg-final { scan-assembler-times "\tsh3add\t" 1 } } */
/* { dg-final { scan-assembler-not "\tczero\\." } } */
/* { dg-final { scan-assembler-not "\tli\t" } } */
