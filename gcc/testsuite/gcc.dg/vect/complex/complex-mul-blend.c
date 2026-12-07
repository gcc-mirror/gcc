/* { dg-do compile } */
/* { dg-require-effective-target float16 } */
/* { dg-add-options float16 } */
/* { dg-add-options arm_v8_3a_fp16_complex_neon } */
/* { dg-additional-options "-ffast-math" } */
/* { dg-additional-options "-mavx512fp16 -mavx512vl" { target { i?86-*-* x86_64-*-* } } } */

/* The second operands are {b[i] * c[i] + k[i], b[i+1] * c[i+1] - k[i+1]}
   and {b[i+1] * c[i+1] + k[i+1], b[i] * c[i] - k[i]}, which are not a
   complex value and its swapped lanes.  */

void
f (_Float16 *restrict d, _Float16 *restrict a, _Float16 *restrict b,
   _Float16 *restrict c, _Float16 *restrict k, int n)
{
  for (int i = 0; i < n; i += 2)
    {
      d[i] = (a[i] * (b[i] * c[i] + k[i])
	      - a[i + 1] * (b[i + 1] * c[i + 1] + k[i + 1]));
      d[i + 1] = (a[i] * (b[i + 1] * c[i + 1] - k[i + 1])
		  + a[i + 1] * (b[i] * c[i] - k[i]));
    }
}

/* { dg-final { scan-tree-dump-not "Found COMPLEX_MUL" "vect" } } */
