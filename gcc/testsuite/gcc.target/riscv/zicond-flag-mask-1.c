/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcbv_zicond -mabi=lp64d -fno-ipa-icf" } */

/* (cond ? -1 : 0) + r is r - cond, so selecting between -1 and a constant
   is a czero of the constant followed by a sub of the flag, with no second
   czero and no register holding -1.  */

#define K 0x0202020202020202L

long f1 (long c) { return c ? -1 : K; }
long f2 (long c) { return c ? K : -1; }
long f3 (long c) { return !c ? -1 : K; }
long f4 (long c) { return !c ? K : -1; }

/* { dg-final { scan-assembler-times "\tczero\\.(eqz|nez)\t" 4 } } */
/* { dg-final { scan-assembler-times "\t(seqz|snez)\t" 4 } } */
/* { dg-final { scan-assembler-times "\tsub\t" 4 } } */
/* { dg-final { scan-assembler-not "\tli\t\[^\n\]*,-1\n" } } */
