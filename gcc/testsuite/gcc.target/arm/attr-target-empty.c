/* { dg-do compile } */
/* { dg-require-effective-target arm_arm_ok } */
/* { dg-require-effective-target arm_thumb2_ok } */
/* { dg-options "-O2 -mthumb" } */

__attribute__((target ("arm", "")))
int f (int a) { return a + 1; } /* { dg-warning "empty string in attribute .target." } */

/* { dg-final { scan-assembler-not "\\.arm" } } */
