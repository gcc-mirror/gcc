/* PR tree-optimization/128728 */
/* { dg-do run } */

/* The high half of an 8-bit product.  A longhand over its 4-bit halves
   split them at 4 bits instead of 2 and dropped the carry out of the
   low partial product.  */

__attribute__((noipa)) int
mulh8 (unsigned char a, unsigned char b)
{
  unsigned char p = (a & 15) * (b & 15);
  return p >> 4;
}

int
main (void)
{
  for (unsigned a = 0; a < 16; a++)
    for (unsigned b = 0; b < 16; b++)
      if (mulh8 (a, b) != (int) ((a * b) >> 4))
	__builtin_abort ();

  return 0;
}
