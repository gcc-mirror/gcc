/* { dg-do compile { target bitint } } */
/* { dg-options "-O2 -Wno-psabi" } */

#if __BITINT_MAXWIDTH__ >= 256
typedef int V __attribute__((vector_size (sizeof (unsigned _BitInt(256)))));
extern int bar (void *) __attribute__((returns_twice));
extern void *buf[64];
void baz (void);

void
foo (unsigned _BitInt(256) *p, V *q, int n)
{
  V v = *q;
  for (int i = 0; i < n; i++)
    {
      bar (buf);
      unsigned _BitInt(256) b;
      __builtin_memcpy (&b, &v, sizeof b);
      v += 1;
      *p = b;
      baz ();
    }
  *q = v;
}
#endif
