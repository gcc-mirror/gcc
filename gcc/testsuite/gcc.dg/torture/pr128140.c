/* PR tree-optimization/128140 */
/* { dg-do run } */
/* { dg-additional-options "-ftree-vectorize" } */

unsigned char x[8], r[8];

/* The constant vector { 253, 254, 255, 0, ... } wraps in lane 3, so the
   difference to { 252, 253, 254, 255, ... } is not uniform.  */

__attribute__((noipa)) void
a (void)
{
  for (int i = 0; i < 8; i++)
    r[i] = x[i] >= (unsigned char) (i + 253) ? x[i] : (unsigned char) (i + 252);
}

int
main (void)
{
  a ();
  if (r[3] != 0)
    __builtin_abort ();
  return 0;
}
