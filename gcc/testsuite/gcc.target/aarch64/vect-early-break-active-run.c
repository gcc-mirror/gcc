/* { dg-do run } */
/* { dg-options "-O3 -march=armv8-a -mautovec-preference=asimd-only -fvect-cost-model=unlimited" } */

/* Exercise every lane, including the big-endian lane order of the compressed
   mask and the bytes selected by EXTRACT_FIRST_ACTIVE.  */

#define N 64
#define TEST(TYPE, NAME, VALUE) \
TYPE a_##NAME[N] __attribute__((aligned (16))); \
TYPE b_##NAME[N] __attribute__((aligned (16))); \
__attribute__((noipa)) int \
index_##NAME (int start) \
{ \
  for (int i = 0; i < N; ++i) \
    if (a_##NAME[i] != b_##NAME[i]) \
      return start + i; \
  return -1; \
} \
__attribute__((noipa)) TYPE \
value_##NAME (void) \
{ \
  TYPE x = 0; \
  for (int i = 0; i < N; ++i) \
    { \
      x = a_##NAME[i] ^ b_##NAME[i]; \
      if (x != 0) \
        break; \
    } \
  return x; \
} \
void \
check_##NAME (void) \
{ \
  for (int i = 0; i < N; ++i) \
    a_##NAME[i] = b_##NAME[i] = 3; \
  for (int i = 0; i < N; ++i) \
    { \
      a_##NAME[i] = (TYPE) (VALUE) ^ 3; \
      if (index_##NAME (100) != 100 + i \
          || value_##NAME () != (TYPE) (VALUE)) \
        __builtin_abort (); \
      a_##NAME[i] = 3; \
    } \
}

TEST (unsigned char, qi, 0x12)
TEST (unsigned short, hi, 0x1234)
TEST (unsigned int, si, 0x12345678)
TEST (unsigned long long, di, 0x123456789abcdef0ULL)

int
main (void)
{
  check_qi ();
  check_hi ();
  check_si ();
  check_di ();
  return 0;
}
