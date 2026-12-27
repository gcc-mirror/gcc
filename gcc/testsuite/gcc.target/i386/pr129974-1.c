/* PR target/129974 */
/* { dg-do compile } */
/* { dg-options "-O2 -masm=att" } */

void
f8 (volatile unsigned *v, unsigned *d)
{
  *d = *v & 0xff;
}

void
f16 (volatile unsigned *v, unsigned *d)
{
  *d = *v & 0xffff;
}

/* The source reads each volatile object once, in its full width.  */
/* { dg-final { scan-assembler-times "\tmovl\t\\\(%\[a-z0-9\]+\\\), %" 2 } } */
/* { dg-final { scan-assembler-not "\tmovz\[bw\]l\t\[^%\]" } } */
