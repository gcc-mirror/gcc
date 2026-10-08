/* { dg-do compile } */
/* { dg-options "-O2 -fgcse-after-reload -msve-vector-bits=256 -fdump-rtl-gcse2" } */

/* X is live across the asm, so it is spilled.  The spill slot is written
   before the branch and X is reloaded after the join, but the register
   that was stored still holds X there.  Copy that register instead of
   loading X again.  */

#include <arm_sve.h>

typedef svuint8_t vec __attribute__ ((arm_sve_vector_bits (256)));

void
f (vec *a, int *q, int c)
{
  svbool_t pg = svptrue_b8 ();
  vec x = svadd_x (pg, a[0], a[1]);
  a[2] = x;
  if (c)
    *q = 0;
  a[3] = svmul_x (pg, x, x);
  asm volatile ("" ::: "z0", "z1", "z2", "z3", "z4", "z5", "z6", "z7",
		"z8", "z9", "z10", "z11", "z12", "z13", "z14", "z15",
		"z16", "z17", "z18", "z19", "z20", "z21", "z22", "z23",
		"z24", "z25", "z26", "z27", "z28", "z29", "z30", "z31");
  a[4] = x;
}

/* { dg-final { scan-rtl-dump {forwarding load from available register: [^\n]*\(reg(/v)?:VNx16QI} "gcse2" } } */
