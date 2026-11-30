/* { dg-do compile } */
/* { dg-options "-march=rv64gcv_zvbb -mabi=lp64d -O3" } */

#include <riscv_vector.h>

/* Load the whole merge operand, then use its upper half as a narrow
   source.  Store at VLMAX so that the tail preserved by _tu is live.  */
#define SHIFT(I, COUNT)							\
  vuint32m8_t d##I = __riscv_vle32_v_u32m8 (in + (I) * vl, vl);		\
  vuint16m4_t s##I = __riscv_vreinterpret_v_u32m4_u16m4		\
    (__riscv_vget_v_u32m8_u32m4 (d##I, 1));				\
  d##I = __riscv_vwsll_vv_u32m8_tu (d##I, s##I, COUNT (s##I), 4);	\
  asm volatile ("" ::: "memory")

#define VECTOR_COUNT(S) (S)
#define IMMEDIATE_COUNT(S) ((vuint16m4_t) {})

/* Keep three results and an independent m8 load live at once, occupying
   all 32 vector registers.  */
#define TEST(NAME, COUNT)						\
  void NAME (const uint32_t *in, uint32_t *out)				\
  {									\
    size_t vl = __riscv_vsetvlmax_e32m8 ();				\
    SHIFT (0, COUNT);							\
    SHIFT (1, COUNT);							\
    SHIFT (2, COUNT);							\
    vuint32m8_t d3 = __riscv_vle32_v_u32m8 (in + 3 * vl, vl);		\
    __riscv_vse32_v_u32m8 (out, d0, vl);				\
    __riscv_vse32_v_u32m8 (out + vl, d1, vl);				\
    __riscv_vse32_v_u32m8 (out + 2 * vl, d2, vl);			\
    __riscv_vse32_v_u32m8 (out + 3 * vl, d3, vl);			\
  }

TEST (test_vv, VECTOR_COUNT)
TEST (test_vi, IMMEDIATE_COUNT)

/* { dg-final { scan-assembler-times {vwsll\.vv\s+(?:v0,v4,v4|v8,v12,v12|v16,v20,v20|v24,v28,v28)\M} 3 } } */
/* { dg-final { scan-assembler-times {vwsll\.vi\s+(?:v0,v4|v8,v12|v16,v20|v24,v28),0\M} 3 } } */
/* Moving a whole m8 result is OK; extracting a narrow source needs no move.  */
/* { dg-final { scan-assembler-not {vmv[124]r\.v|csrr} } } */
