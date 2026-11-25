/* { dg-do compile } */
/* { dg-options "-O2 -march=armv8-a" } */

/* HFmode has no conditional move here, so the select is expanded as a branch.
   Each arm is stored into M directly, so only the update of M needs a
   move.  */

_Float16
maxh (long n, const _Float16 *x)
{
  _Float16 m = 0;
  for (long i = 0; i < n; ++i)
    m = m < x[i] ? x[i] : m;
  return m;
}

/* { dg-final { scan-assembler-times {\tmov\tv[0-9]+\.h\[0\], v[0-9]+\.h\[0\]} 1 } } */
