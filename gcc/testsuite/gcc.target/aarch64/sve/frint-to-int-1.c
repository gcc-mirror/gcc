/* { dg-do compile } */
/* { dg-options "-O3 -ffast-math -mautovec-preference=sve-only" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#include <math.h>
#include <stdint.h>

/*
** test_ceilf_float_int32_t:
**	...
**	ld1w	z[0-9]+\.s, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frintp	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	st1w	z[0-9]+\.s, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_ceilf_float_int64_t:
**	...
**	ld1w	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frintp	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.s
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_ceil_double_int32_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frintp	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.d
**	st1w	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_ceil_double_int64_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frintp	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_floorf_float_int32_t:
**	...
**	ld1w	z[0-9]+\.s, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frintm	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	st1w	z[0-9]+\.s, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_floorf_float_int64_t:
**	...
**	ld1w	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frintm	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.s
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_floor_double_int32_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frintm	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.d
**	st1w	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_floor_double_int64_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frintm	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_roundf_float_int32_t:
**	...
**	ld1w	z[0-9]+\.s, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frinta	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	st1w	z[0-9]+\.s, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_roundf_float_int64_t:
**	...
**	ld1w	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frinta	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.s
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_round_double_int32_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frinta	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.d
**	st1w	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_round_double_int64_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frinta	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_rintf_float_int32_t:
**	...
**	ld1w	z[0-9]+\.s, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frintx	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	st1w	z[0-9]+\.s, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_rintf_float_int64_t:
**	...
**	ld1w	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 2\]
**	frintx	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.s
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.s
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

/*
** test_rint_double_int32_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frintx	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.s, p[0-7]/m, z[0-9]+\.d
**	st1w	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 2\]
**	...
*/

/*
** test_rint_double_int64_t:
**	...
**	ld1d	z[0-9]+\.d, p[0-7]/z, \[x1, x[0-9]+, lsl 3\]
**	frintx	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	fcvtzs	z[0-9]+\.d, p[0-7]/m, z[0-9]+\.d
**	st1d	z[0-9]+\.d, p[0-7], \[x0, x[0-9]+, lsl 3\]
**	...
*/

#define TEST(IN_TYPE, OUT_TYPE, ROUND_FN)			\
void								\
test_##ROUND_FN##_##IN_TYPE##_##OUT_TYPE			\
  (OUT_TYPE *restrict out, IN_TYPE *restrict in, int n)		\
{								\
  for (int i = 0; i < n; ++i)					\
    out[i] = (OUT_TYPE) ROUND_FN (in[i]);			\
}

#define TEST_ALL(IN_TYPE, ROUND_FN)				\
  TEST (IN_TYPE, int32_t, ROUND_FN)				\
  TEST (IN_TYPE, int64_t, ROUND_FN)

TEST_ALL (float, ceilf)
TEST_ALL (double, ceil)

TEST_ALL (float, floorf)
TEST_ALL (double, floor)

TEST_ALL (float, roundf)
TEST_ALL (double, round)

TEST_ALL (float, rintf)
TEST_ALL (double, rint)
