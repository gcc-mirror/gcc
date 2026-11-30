/* { dg-do compile } */
/* { dg-options "-march=rv64gcb_zicond -mabi=lp64d" { target { rv64 } } } */
/* { dg-options "-march=rv32gcb_zicond -mabi=ilp32f" { target { rv32 } } } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" } } */

/* With the zero arm second and a code that is not a single scc insn, the
   reversed form has the zero arm first, so there is nothing to gain over
   slt + li + czero.  This must keep using czero.  */

long f1 (long a, long b) { return a >= b ? 3 : 0; }
long f2 (long a, long b) { return a < b ? 0 : 3; }
long f3 (long a, long b) { return a <= b ? 3 : 0; }
long f4 (long a, long b) { return a > b ? 0 : 3; }
long f5 (long a) { return a > 10 ? 3 : 0; }
long f6 (long a) { return a >= 10 ? 3 : 0; }
long f7 (unsigned long a, unsigned long b) { return a >= b ? 3 : 0; }
long f8 (unsigned long a) { return a > 10 ? 3 : 0; }

/* { dg-final { scan-assembler-times "\tczero\\.(eqz|nez)\t" 8 } } */
/* { dg-final { scan-assembler-not "\tsh\[123\]add\t" } } */
