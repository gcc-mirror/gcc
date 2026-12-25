/* PR rtl-optimization/129845 */
/* { dg-do run } */

#if __SIZEOF_SHORT__ == 2 && __SIZEOF_LONG_LONG__ == 8
typedef unsigned short v4hi __attribute__ ((vector_size (8)));
typedef unsigned long long ull;

union U { unsigned short s[4]; ull l; };

__attribute__((noipa)) ull
foo (unsigned short *a)
{
  union U u;
  for (int i = 0; i < 4; i++)
    u.s[i] = a[i] >> 1;
  return u.l & 0xffffffffffffffULL;
}

__attribute__((noipa)) ull
bar (v4hi *p)
{
  union { v4hi v; ull l; } u;
  u.v = *p >> 1;
  return u.l & 0xffffffffffffffULL;
}
#endif

int
main ()
{
#if __SIZEOF_SHORT__ == 2 && __SIZEOF_LONG_LONG__ == 8
  unsigned short a[4] = { 0, 1, 0, 0 };
  v4hi v = { 0, 1, 0, 0 };
  if (foo (a) != 0)
    __builtin_abort ();
  if (bar (&v) != 0)
    __builtin_abort ();
#endif
  return 0;
}
