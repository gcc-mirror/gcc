/* PR target/129974 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -masm=att" } */

void
f32 (volatile unsigned long long *v, unsigned long long *d)
{
  *d = *v & 0xffffffff;
}

/* The source reads the volatile object once, in its full width.  */
/* { dg-final { scan-assembler-times "\tmovq\t\\\(%\[a-z0-9\]+\\\), %" 1 } } */
/* { dg-final { scan-assembler-not "\tmovl\t\\\(" } } */
