/* { dg-do run } */

/* avr-ifelse fused "e >= 0" and "e == -1" into one compare with -1
   placed before the first branch.  The compare took the scratch of
   the second cbranch, which is only free on the fallthrough path of
   the first one; on the "e >= 0" path it still held w.  */

typedef __INT32_TYPE__ int32_t;

__attribute__((noipa))
int32_t f (int32_t e, int32_t w)
{
  if (e < 0)
    return e < -1 ? 0 : 7;
  return w + e;
}

int main (void)
{
  if (f (0, 0x12345678) != 0x12345678
      || f (-1, 0x12345678) != 7
      || f (-2, 0x12345678) != 0
      || f (3, 0x12345678) != 0x1234567b)
    __builtin_abort ();
  return 0;
}
