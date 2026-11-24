/* PR target/128923 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -fgimple -Wno-psabi" } */

/* The mask of a V2SF select need not have a valid V4SImode lowpart
   subreg, e.g. when it is a V2SI view of a DFmode register.  */

typedef float v2sf __attribute__((vector_size (8)));
typedef int v2si __attribute__((vector_size (8)));
typedef v2si v2sib __attribute__((vector_mask));

v2sf __GIMPLE (ssa)
foo (double x, v2sf c, v2sf d)
{
  v2sib m;
  v2sf r;

__BB(2):
  m_2 = __VIEW_CONVERT <v2sib> (x_1(D));
  r_5 = m_2 ? c_3(D) : d_4(D);
  return r_5;
}
