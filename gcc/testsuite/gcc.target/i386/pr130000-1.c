/* PR target/130000 */
/* { dg-do run } */
/* { dg-options "-O2 -mno-stv" } */

#ifdef __SIZEOF_INT128__
typedef unsigned __int128 D;
#else
typedef unsigned long long D;
#endif
typedef D __attribute__((may_alias)) DA;
#define BITS (sizeof (D) * 4)

/* *q can alias the first store, but not the second one.  */

__attribute__((noipa)) int
foo (D *p, int *q)
{
  *(DA *) p = *p & (((D) 3 << BITS) | 5);
  int r = *q;
  *p = 0;
  return r;
}

int
main (void)
{
  union { D d; int i; } u = { ((D) 0xff << BITS) | 0xff };
  if (foo (&u.d, &u.i) != 5)
    __builtin_abort ();
  return 0;
}
