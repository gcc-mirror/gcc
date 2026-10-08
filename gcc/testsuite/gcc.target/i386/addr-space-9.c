/* { dg-do compile } */
/* { dg-options "-O2 -fno-dse" } */
/* { dg-additional-options "-fno-pic" { target ia32 } } */

/* *P and *Q are different memory locations with the same address.  The
   stored value is also in TAB, a generic memory location.  The load from
   Q must not reuse that value.  */

static const long tab[4] = { 1, 2, 3, 4 };

long
f (int i, long __seg_gs *p)
{
  long *q = (long *) (__UINTPTR_TYPE__) p;
  *p = tab[i];
  return *q;
}

/* { dg-final { scan-assembler-times {\tmov[lq]\t\(%[a-z0-9]+\), %} 1 } } */
