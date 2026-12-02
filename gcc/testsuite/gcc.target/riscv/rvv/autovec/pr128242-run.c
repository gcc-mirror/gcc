/* PR target/128242 */
/* { dg-do run } */
/* { dg-require-effective-target "riscv_zvbb_ok" } */
/* { dg-require-effective-target "riscv_v_ok" } */
/* { dg-add-options "riscv_v" } */
/* { dg-add-options "riscv_zvbb" } */
/* { dg-additional-options "-std=gnu99 -fno-vect-cost-model" } */

/* Check every amount of the functions in pr128242.h.  */

#include "pr128242.h"

/* Compute the expected value out of line, so that the checks are not
   vectorized with the same patterns.  */
__attribute__ ((noipa)) u64
ref (u64 a, int s)
{
  return a << s;
}

#define CHECK(D, A, S) \
  if ((D) != (__typeof__ (D)) ref ((A), (S))) __builtin_abort ()

/* Call CALL, then check D[I] against A[I] shifted by S for every I.  */
#define TEST(CALL, D, A, S)						\
  do									\
    {									\
      CALL;								\
      for (int i = 0; i < N; i++)					\
	CHECK (D[i], A[i], S);						\
    }									\
  while (0)

int
main (void)
{
  u8 a8[N], s8[N];
  u16 a16[N], d16[N], s16[N];
  u32 d32[N];
  int s32[N];

  /* The amounts go up to 31 for 8-bit and up to 63 for 16-bit operands.  */
  for (int i = 0; i < N; i++)
    {
      a8[i] = 0x81 + i;
      a16[i] = 0x8001 + i;
      s8[i] = i % 32;
      s16[i] = i;
    }

  for (int i = 0; i < N; i++)
    s32[i] = s8[i];
  TEST (vv_8_s32 (d16, a8, s32, N), d16, a8, s8[i]);
  TEST (vv_8_u8 (d16, a8, s8, N), d16, a8, s8[i]);

  for (int i = 0; i < N; i++)
    s32[i] = s16[i];
  TEST (vv_16_s32 (d32, a16, s32, N), d32, a16, s16[i]);
  TEST (vv_16_u16 (d32, a16, s16, N), d32, a16, s16[i]);

  for (int s = 0; s < 32; s++)
    TEST (vx_8 (d16, a8, s, N), d16, a8, s);
  for (int s = 0; s < 64; s++)
    TEST (vx_16 (d32, a16, s, N), d32, a16, s);

  TEST (vi_8_7 (d16, a8, N), d16, a8, 7);
  TEST (vi_8_15 (d16, a8, N), d16, a8, 15);
  TEST (vi_8_16 (d16, a8, N), d16, a8, 16);
  TEST (vi_8_31 (d16, a8, N), d16, a8, 31);
  TEST (vi_16_15 (d32, a16, N), d32, a16, 15);
  TEST (vi_16_31 (d32, a16, N), d32, a16, 31);
  TEST (vi_16_32 (d32, a16, N), d32, a16, 32);
  TEST (vi_16_63 (d32, a16, N), d32, a16, 63);
  return 0;
}
