/* { dg-do compile } */
/* { dg-options "-O2" } */

#include <arm_neon.h>

#define DEF(NAME, VTYPE, STYPE, ADDLP, ADDV)	\
  STYPE						\
  NAME (VTYPE x, int c, STYPE k)		\
  {						\
    __typeof__ (ADDLP (x)) t = ADDLP (x);	\
    if (c)					\
      return ADDV (t) + k;			\
    if (k)					\
      return ADDV (t) * k;			\
    return 0;					\
  }

DEF (s8q, int8x16_t, int16_t, vpaddlq_s8, vaddvq_s16)
DEF (u8q, uint8x16_t, uint16_t, vpaddlq_u8, vaddvq_u16)
DEF (s16q, int16x8_t, int32_t, vpaddlq_s16, vaddvq_s32)
DEF (u16q, uint16x8_t, uint32_t, vpaddlq_u16, vaddvq_u32)
DEF (s32q, int32x4_t, int64_t, vpaddlq_s32, vaddvq_s64)
DEF (u32q, uint32x4_t, uint64_t, vpaddlq_u32, vaddvq_u64)
DEF (s8, int8x8_t, int16_t, vpaddl_s8, vaddv_s16)
DEF (u8, uint8x8_t, uint16_t, vpaddl_u8, vaddv_u16)
DEF (s16, int16x4_t, int32_t, vpaddl_s16, vaddv_s32)
DEF (u16, uint16x4_t, uint32_t, vpaddl_u16, vaddv_u32)
