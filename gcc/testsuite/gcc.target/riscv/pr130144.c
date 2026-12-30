/* Zvfhmin supports indexed half-precision memory operations.  */
/* { dg-do compile } */
/* { dg-options "-O2 -march=rv32gcv_zvfhmin -mabi=ilp32d" { target rv32 } } */
/* { dg-options "-O2 -march=rv64gcv_zvfhmin -mabi=lp64d" { target rv64 } } */

#include <riscv_vector.h>

#define TEST_INDEXED_LOAD(LMUL)						\
  vfloat16##LMUL##_t							\
  test_vloxei16_f16##LMUL (const _Float16 *base,			\
			   vuint16##LMUL##_t index, size_t vl)		\
  {									\
    return __riscv_vloxei16_v_f16##LMUL (base, index, vl);		\
  }									\
									\
  vfloat16##LMUL##_t							\
  test_vluxei16_f16##LMUL (const _Float16 *base,			\
			   vuint16##LMUL##_t index, size_t vl)		\
  {									\
    return __riscv_vluxei16_v_f16##LMUL (base, index, vl);		\
  }

TEST_INDEXED_LOAD (mf4)
TEST_INDEXED_LOAD (mf2)
TEST_INDEXED_LOAD (m1)
TEST_INDEXED_LOAD (m2)
TEST_INDEXED_LOAD (m4)
TEST_INDEXED_LOAD (m8)

void
store (_Float16 *base, vuint16m1_t index, vfloat16m1_t data, size_t vl)
{
  __riscv_vsoxei16_v_f16m1 (base, index, data, vl);
  __riscv_vsuxei16_v_f16m1 (base, index, data, vl);
}

void
masked (_Float16 *base, vuint16m1_t index, vbool16_t mask, size_t vl)
{
  vfloat16m1_t x = __riscv_vluxei16_v_f16m1_m (mask, base, index, vl);
  __riscv_vsoxei16_v_f16m1_m (mask, base, index, x, vl);
}

/* { dg-final { scan-assembler-times {vloxei16\.v} 6 } } */
/* { dg-final { scan-assembler-times {vluxei16\.v} 7 } } */
/* { dg-final { scan-assembler-times {vsoxei16\.v} 2 } } */
/* { dg-final { scan-assembler-times {vsuxei16\.v} 1 } } */
