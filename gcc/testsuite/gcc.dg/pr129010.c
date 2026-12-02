/* PR rtl-optimization/129010 */
/* { dg-do run { target int128 } } */
/* { dg-options "-O2" } */

int a;
typedef unsigned __int128 U;

int
main ()
{
#if __SIZEOF_LONG_LONG__ == 8 && __CHAR_BIT__ == 8
  long b = 0;
  for (int c = 0; c < 112; c += 9)
    {
      int *d = &a;
      U v = (U) (unsigned long long) ((U) c >> 2) << 64 | (d != 0);
      b += (long long) ((__int128) v >> 33) != 0;
    }
  if (b != 12)
    __builtin_abort ();
#endif
}
