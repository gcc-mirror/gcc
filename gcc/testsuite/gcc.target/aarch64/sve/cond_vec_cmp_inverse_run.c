/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O3 -fno-trapping-math -fno-vect-cost-model -march=armv8-a+sve -mautovec-preference=sve-only -fdump-tree-isel" } */

/* Inverting a masked comparison must leave inactive lanes false.  */
#define TEST(NAME, CMP) \
__attribute__((noipa)) void \
NAME (int *restrict out, const int *restrict mask, \
      const float *restrict a, const float *restrict b) \
{ \
  for (unsigned i = 0; i < 16; ++i) \
    out[i] = mask[i] && (CMP); \
}

TEST (ordered, !__builtin_isunordered (a[i], b[i]))
TEST (unlt, !(a[i] >= b[i]))
TEST (unle, !(a[i] > b[i]))
TEST (ungt, !(a[i] <= b[i]))
TEST (unge, !(a[i] < b[i]))

#define CHECK(NAME, X, Y, Z) \
  do { \
    const int expected[16] = {0, X, Y, Z}; \
    NAME (out, mask, a, b); \
    if (__builtin_memcmp (out, expected, sizeof out) != 0) \
      __builtin_abort (); \
  } while (0)

int
main (void)
{
  const int mask[16] = {0, 1, 1, 1};
  const float a[16] = {0, 0, 2, __builtin_nanf ("")};
  const float b[16] = {1, 1, 1, 1};
  int out[16];
  CHECK (ordered, 1, 1, 0);
  CHECK (unlt, 1, 0, 1);
  CHECK (unle, 1, 0, 1);
  CHECK (ungt, 0, 1, 1);
  CHECK (unge, 0, 1, 1);
  return 0;
}

/* { dg-final { scan-tree-dump "\\.COND_VEC_CMP" "isel" } } */
