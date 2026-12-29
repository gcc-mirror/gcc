/* PR target/127851 */
/* { dg-do compile { target { ! { *-*-darwin* *-*-mingw* *-*-cygwin* } } } } */
/* { dg-options "-O2 -fno-pic -mno-stv -masm=att" } */

/* As volatile-fuse-order-1.c for a doubleword compare: both halves of x
   must be read before y.  */

#ifdef __SIZEOF_INT128__
typedef unsigned __int128 D;
#else
typedef unsigned long long D;
#endif

extern volatile D x, y, v, w;

int
f (void)
{
  D a = x;
  D b = y;
  return a == b;
}

/* The expander gets two volatile MEMs here and must not put both into the
   compare insn.  */

int
g (void)
{
  return __builtin_memcmp ((void *) &v, (void *) &w, sizeof (D)) == 0;
}

/* { dg-final { scan-assembler-times {\s_?x\M} 2 } } */
/* { dg-final { scan-assembler-times {\s_?y\M} 2 } } */
/* { dg-final { scan-assembler-not {\s_?y\M.*\s_?x\M} } } */
