/* { dg-do compile } */
/* { dg-options "-O3 -fdump-tree-vect-details --save-temps --param=vect-hssr-usage=3" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#include <stdint.h>

#define type uint16_t

type call [[gnu::simd, gnu::const]] (type);

void foo(
        type * const restrict dst1,
        type * const restrict src1,
        type * const restrict src1b,
        type * const restrict src2,
        unsigned int n)
{

    for (int i = 0; i < n; i++) {
        type v1b = call (src1b[i]);
        type v1 = src1[i];
        if (v1 == v1b) {break;}
        type v2 = src2[i];
        dst1[i] = v1 + v2;
    }
}

/* Does not currently work as the call may clobber the HSSR state, and even
   if the call is not between a HSSR load and the call, it would need to be
   reset after the call.  */

/* { dg-final { scan-tree-dump "Analysis succeeded with vector mode VNx8HI and HSSR" "vect" { xfail *-*-* } } } */

// Make sure the call does not come between the loads and the rdffr
// As the call can clobber the HSSR state
/*
** foo:: { xfail *-*-*}
** ...
** 	ldff1h	z[0-9]+\.h, p[0-9]/z, \[x[0-9]+.*\]
** 	ldff1h	z[0-9]+\.h, p[0-9]/z, \[x[0-9]+.*\]
** ...
** 	rdffrs	p[0-9]+.b, p[0-9]+/z
** ...
** 	b.nlast	\.L[0-9]+
** ...
** 	bl	_ZGVsMxv_call
** ...
*/

/* { dg-final { scan-tree-dump-not {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
