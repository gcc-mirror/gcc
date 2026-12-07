/* { dg-do run { target { ! avr_tiny } } } */
/* { dg-additional-options "-std=gnu99" } */

/* A 4-byte __flash load into r28..r31 got bytes 2 and 3 swapped.
   The loop keeps enough values live across calls that the load of
   c[0] lands in the call-saved registers that overlap Z.  */

typedef __INT32_TYPE__ int32_t;

const __flash int32_t tab[2][10] =
{
  { 0, 1, 2, 3, 4, 5, 6, 7, 8, 9 },
  { 0x11223344, 0x01020304, 0x05060708, 0x090a0b0c, 0x0d0e0f10,
    0x11121314, 0x15161718, 0x191a1b1c, 0x1d1e1f20, 0x21222324 }
};

__attribute__((noipa))
int32_t g (int32_t a, int32_t b)
{
  return a ^ b;
}

__attribute__((noipa))
int32_t f (int32_t x, int32_t *e, int i)
{
  const __flash int32_t *c = tab[i];
  int32_t q = c[9];
  for (int k = 8; k >= 1; k--)
    q = g (c[k], g (x, q));
  *e = c[0];
  return q;
}

int main (void)
{
  int32_t e;
  f (0x55aa55aa, &e, 1);
  if (e != 0x11223344)
    __builtin_abort ();
  return 0;
}
