/* PR target/130020 */
/* { dg-do compile } */
/* { dg-options "-O2 -fgimple -mavx512fp16 -mavx512vl" } */

typedef _Float16 v2hf __attribute__ ((vector_size (4)));
typedef v2hf v2hfb __attribute__ ((vector_mask));
typedef int v2si __attribute__ ((vector_size (8)));
typedef float v2sf __attribute__ ((vector_size (8)));

#define SELECT(NAME, TYPE, A, B)		\
TYPE __GIMPLE (ssa)				\
NAME (double x, TYPE y, v2hf a, v2hf b)		\
{						\
  TYPE p;					\
  v2hfb m;					\
  TYPE r;					\
						\
__BB(2):					\
  p_1 = __VIEW_CONVERT <TYPE> (x_2(D));		\
  m_3 = a_4(D) > b_5(D);			\
  r_6 = m_3 ? A : B;				\
  return r_6;					\
}

SELECT (f1, v2si, p_1, y_7(D))
SELECT (f2, v2si, y_7(D), p_1)
SELECT (f3, v2sf, p_1, y_7(D))
SELECT (f4, v2sf, y_7(D), p_1)
