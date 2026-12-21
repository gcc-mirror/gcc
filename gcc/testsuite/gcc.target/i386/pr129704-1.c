/* PR target/129704 */
/* { dg-do run } */
/* { dg-options "-O2 -mno-stv" } */

#ifdef __x86_64__
typedef unsigned __int128 W;
#else
typedef unsigned long long W;
#endif

#define S sizeof (W)
#define HI ((~(W) 0 / 3 * 2) << (S * 4))
#define M1 (~(W) 0 << (S * 4))

/* The high halves of the elements differ, and for each function the
   low half of the result is the offset of an element other than the
   one that is loaded.  */
W a[4] = { 0, 2 * S, M1 | S, M1 | S };
W b1 = HI | S;
W b2 = HI | 2 * S;
W b3 = HI | 3 * S;

#define MEM(B) (*(W *) ((char *) a + (unsigned long) (B)))

__attribute__((noipa)) W f_add (void) { return b1 + MEM (b1); }
__attribute__((noipa)) W f_sub (void) { return b2 - MEM (b2); }
__attribute__((noipa)) W f_and (void) { return b3 & MEM (b3); }
__attribute__((noipa)) W f_ior (void) { return b1 | MEM (b1); }
__attribute__((noipa)) W f_xor (void) { return b1 ^ MEM (b1); }

int
main (void)
{
  if (f_add () != b1 + a[1])
    __builtin_abort ();
  if (f_sub () != b2 - a[2])
    __builtin_abort ();
  if (f_and () != (b3 & a[3]))
    __builtin_abort ();
  if (f_ior () != (b1 | a[1]))
    __builtin_abort ();
  if (f_xor () != (b1 ^ a[1]))
    __builtin_abort ();
  return 0;
}
