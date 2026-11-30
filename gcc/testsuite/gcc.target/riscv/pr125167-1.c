/* { dg-do compile } */
/* { dg-options "-march=rv64gcb_zicond -mabi=lp64d -fno-ipa-icf" { target { rv64 } } } */
/* { dg-options "-march=rv32gcb_zicond -mabi=ilp32f -fno-ipa-icf" { target { rv32 } } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" } } */

/* A select between K and 0 where K is 2^n + 1 is flag * K, which is
   flag + (flag << n): one shNadd of the flag with itself.  No li and no
   czero are needed.  When the zero arm is first, reverse the condition and
   swap the arms so that the flag comes from a single scc insn.  */

long f1 (long a, long b) { return a < b ? 3 : 0; }
long f2 (long a, long b) { return a < b ? 5 : 0; }
long f3 (long a, long b) { return a < b ? 9 : 0; }
long f4 (unsigned long a, unsigned long b) { return a < b ? 3 : 0; }

/* Reversed: ge -> lt, le -> gt, geu -> ltu.  */
long f5 (long a, long b) { return a >= b ? 0 : 3; }
long f6 (long a, long b) { return a <= b ? 0 : 5; }
long f7 (long a) { return a >= 10 ? 0 : 9; }
long f8 (unsigned long a, unsigned long b) { return a >= b ? 0 : 3; }

/* { dg-final { scan-assembler-times "\tslt\t" 4 } } */
/* { dg-final { scan-assembler-times "\tslti\t" 1 } } */
/* { dg-final { scan-assembler-times "\tsltu\t" 2 } } */
/* { dg-final { scan-assembler-times "\tsgt\t" 1 } } */
/* { dg-final { scan-assembler-times "\tsh1add\t" 4 } } */
/* { dg-final { scan-assembler-times "\tsh2add\t" 2 } } */
/* { dg-final { scan-assembler-times "\tsh3add\t" 2 } } */
/* { dg-final { scan-assembler-not "\tczero\\." } } */
/* { dg-final { scan-assembler-not "\tli\t" } } */
