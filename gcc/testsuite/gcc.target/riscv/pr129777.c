/* PR target/129777 */
/* { dg-do compile { target { rv64 } } } */
/* { dg-options "-O2 -march=rv64gc_xtheadmemidx_xtheadfmemidx -mabi=lp64d" } */

/* The upper half of a long index need not be a sign extension of
   its low word.  Check both unscaled and scaled accesses.  */

unsigned char
load_byte (unsigned char *p, long i)
{
  return p[(int) i];
}

void
store_word (int *p, long i, int x)
{
  p[(int) i] = x;
}

float
load_float (float *p, long i)
{
  return p[(int) i];
}

/* { dg-final { scan-assembler-times {\msext\.w\M} 3 } } */
