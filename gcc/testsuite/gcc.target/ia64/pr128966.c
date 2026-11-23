/* PR target/128966 */
/* { dg-do run } */
/* Leave no callee-saved FR free, so that values live across a call are
   caller-saved in RFmode with stf.spill and ldf.fill.  */
/* { dg-options "-O2 -ffixed-f2 -ffixed-f3 -ffixed-f4 -ffixed-f5 -ffixed-f16 -ffixed-f17 -ffixed-f18 -ffixed-f19 -ffixed-f20 -ffixed-f21 -ffixed-f22 -ffixed-f23 -ffixed-f24 -ffixed-f25 -ffixed-f26 -ffixed-f27 -ffixed-f28 -ffixed-f29 -ffixed-f30 -ffixed-f31" } */

/* The restore of W after the call to NAME##_sink must not be folded into
   the copy to the argument register as an XF, DF or SF load, because the
   slot holds the stf.spill register image.  */

#define TEST(T, NAME)						\
  __attribute__((noipa)) void NAME##_sink (T x) { }		\
  __attribute__((noipa)) void					\
  NAME##_check (T x)						\
  {								\
    if (x != 3)							\
      __builtin_abort ();					\
  }								\
  __attribute__((noipa)) T					\
  NAME (T *a, int n, T w)					\
  {								\
    T s = 0;							\
    for (int i = 0; i < n; i++)					\
      {								\
	s += a[i] * w;						\
	if (__builtin_expect (a[i] == 0, 0))			\
	  {							\
	    NAME##_sink (s);					\
	    NAME##_check (w);					\
	  }							\
	s = s * w;						\
      }								\
    return s;							\
  }

TEST (long double, tl)
TEST (double, td)
TEST (float, tf)

int
main (void)
{
  long double al[2] = { 1, 0 };
  double ad[2] = { 1, 0 };
  float af[2] = { 1, 0 };

  tl (al, 2, 3);
  td (ad, 2, 3);
  tf (af, 2, 3);
  return 0;
}
