/* PR target/129189 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -mno-avx" } */

/* -copysign (x, negative) is fabs (x): a single AND with the abs mask,
   not an OR and an XOR with the sign mask.  */

float f (float x) { return -__builtin_copysignf (x, -1.0f); }
double d (double x) { return -__builtin_copysign (x, -1.0); }

/* { dg-final { scan-assembler-times "\tandp\[sd\]\t" 2 } } */
/* { dg-final { scan-assembler-not "\txorp\[sd\]\t" } } */
/* { dg-final { scan-assembler-not "\torp\[sd\]\t" } } */
