/* PR target/129189 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -mavx" } */

/* As pr129189-3.c, for the AVX alternatives.  */

float f (float x) { return -__builtin_copysignf (x, -1.0f); }
double d (double x) { return -__builtin_copysign (x, -1.0); }

/* { dg-final { scan-assembler-times "\tvandp\[sd\]\t" 2 } } */
/* { dg-final { scan-assembler-not "\tvxorp\[sd\]\t" } } */
/* { dg-final { scan-assembler-not "\tvorp\[sd\]\t" } } */
