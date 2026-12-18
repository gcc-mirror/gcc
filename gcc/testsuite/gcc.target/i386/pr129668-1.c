/* PR target/129668 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -masm=att" } */

long
foo (void)
{
  return *(__seg_fs long *) 0x7ffffffffL;
}

/* { dg-final { scan-assembler "fs movabsq\[ \t\]+34359738367, %rax" { target lp64 } } } */
