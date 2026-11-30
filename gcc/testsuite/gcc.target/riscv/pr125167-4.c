/* { dg-do compile } */
/* { dg-options "-march=rv64gcb_zicond -mabi=lp64d -fno-ipa-icf" { target { rv64 } } } */
/* { dg-options "-march=rv32gcb_zicond -mabi=ilp32f -fno-ipa-icf" { target { rv32 } } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" } } */

/* K * flag with K of 3, 5 or 9 for every signed and unsigned ordered
   comparison that is, or whose reverse is, a single scc insn, with the
   constant in either arm.  The ones that are not (a >= b ? 3 : 0 and so on)
   need a czero and are left alone.  */

long s1 (long a, long b) { return a < b ? 3 : 0; }
long s2 (long a, long b) { return a >= b ? 0 : 3; }
long s3 (long a, long b) { return a > b ? 5 : 0; }
long s4 (long a, long b) { return a <= b ? 0 : 5; }
long s5 (long a, long b) { return a < 10 ? 9 : 0; }
long s6 (long a, long b) { return a >= 10 ? 0 : 9; }
long s7 (long a, long b) { return a <= 10 ? 3 : 0; }
long s8 (long a, long b) { return a > 10 ? 0 : 3; }
long s9 (long a, long b) { return a > 0 ? 5 : 0; }
long s10 (long a, long b) { return a <= 0 ? 0 : 5; }

unsigned long u11 (unsigned long a, unsigned long b) { return a < b ? 3 : 0; }
unsigned long u12 (unsigned long a, unsigned long b) { return a >= b ? 0 : 3; }
unsigned long u13 (unsigned long a, unsigned long b) { return a > b ? 5 : 0; }
unsigned long u14 (unsigned long a, unsigned long b) { return a <= b ? 0 : 5; }
unsigned long u15 (unsigned long a, unsigned long b) { return a < 10 ? 9 : 0; }
unsigned long u16 (unsigned long a, unsigned long b) { return a >= 10 ? 0 : 9; }
unsigned long u17 (unsigned long a, unsigned long b) { return a <= 10 ? 3 : 0; }
unsigned long u18 (unsigned long a, unsigned long b) { return a > 10 ? 0 : 3; }

/* { dg-final { scan-assembler-times "\tslt\t" 2 } } */
/* { dg-final { scan-assembler-times "\tsgt\t" 4 } } */
/* { dg-final { scan-assembler-times "\tslti\t" 4 } } */
/* { dg-final { scan-assembler-times "\tsltu\t" 2 } } */
/* { dg-final { scan-assembler-times "\tsgtu\t" 2 } } */
/* { dg-final { scan-assembler-times "\tsltiu\t" 4 } } */
/* { dg-final { scan-assembler-times "\tsh1add\t" 8 } } */
/* { dg-final { scan-assembler-times "\tsh2add\t" 6 } } */
/* { dg-final { scan-assembler-times "\tsh3add\t" 4 } } */
/* { dg-final { scan-assembler-not "\tczero\\." } } */
/* { dg-final { scan-assembler-not "\tli\t" } } */
