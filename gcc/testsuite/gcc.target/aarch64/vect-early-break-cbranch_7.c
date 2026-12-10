/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-schedule-insns -fno-reorder-blocks -fno-schedule-insns2 --param aarch64-autovec-preference=asimd-only -fdump-tree-vect-details" } */
/* { dg-final { check-function-bodies "**" "" "" { target lp64 } } } */

#pragma GCC target "+nosve"

void *a[640] = { 0 };

void sink (void **);

/*
** f1:
**	...
**	ldp	q[0-9]+, q[0-9]+, \[[x0-9]+.*\]
**	cmeq	v[0-9]+.2d, v[0-9]+.2d, v[0-9]+.2d
**	cmeq	v[0-9]+.2d, v[0-9]+.2d, v[0-9]+.2d
**	addhn	v[0-9]+.2s, v[0-9]+.2d, v[0-9]+.2d
**	fmov	x[0-9]+, d[0-9]+
**	cbz	x[0-9]+, \.L[0-9]+
**	...
*/
void
f1 (void *x, unsigned long n)
{
  void **end = a + n;
  for (void **p = a; p != end; ++p)
    if (*p == x)
      {
	sink (p);
	return;
      }
}

/* { dg-final { scan-tree-dump "loop vectorized using 16 byte vectors and unroll factor 4" "vect" } } */
