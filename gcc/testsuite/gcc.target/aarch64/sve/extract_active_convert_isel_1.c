/* { dg-do compile } */
/* { dg-options "-O2 -fgimple -fno-trapping-math -march=armv8-a+sve" } */

#include <arm_sve.h>

typedef svint32_t mask32_t __attribute__((vector_mask));

float __GIMPLE (ssa, startwith ("isel"))
first_s32_to_f32 (svint32_t x, svint32_t y)
{
  mask32_t pred;
  svfloat32_t converted;
  float result;
__BB(2):
  pred_5 = x_1(D) < y_2(D);
  converted_3 = (svfloat32_t) x_1(D);
  result_4 = .EXTRACT_FIRST_ACTIVE (pred_5, converted_3);
  return result_4;
}

float __GIMPLE (ssa, startwith ("isel"))
last_s32_to_f32 (svint32_t x, svint32_t y)
{
  mask32_t pred;
  svfloat32_t converted;
  float result;
__BB(2):
  pred_5 = x_1(D) < y_2(D);
  converted_3 = (svfloat32_t) x_1(D);
  result_4 = .EXTRACT_LAST_ACTIVE (pred_5, converted_3);
  return result_4;
}

int __GIMPLE (ssa, startwith ("isel"))
first_f32_to_s32 (svfloat32_t x, svfloat32_t y)
{
  mask32_t pred;
  svint32_t converted;
  int result;
__BB(2):
  pred_5 = x_1(D) < y_2(D);
  converted_3 = (svint32_t) x_1(D);
  result_4 = .EXTRACT_FIRST_ACTIVE (pred_5, converted_3);
  return result_4;
}

int __GIMPLE (ssa, startwith ("isel"))
last_f32_to_s32 (svfloat32_t x, svfloat32_t y)
{
  mask32_t pred;
  svint32_t converted;
  int result;
__BB(2):
  pred_5 = x_1(D) < y_2(D);
  converted_3 = (svint32_t) x_1(D);
  result_4 = .EXTRACT_LAST_ACTIVE (pred_5, converted_3);
  return result_4;
}

unsigned __GIMPLE (ssa, startwith ("isel"))
last_s32_to_u32 (svint32_t x, svint32_t y)
{
  mask32_t pred;
  svuint32_t converted;
  unsigned result;
__BB(2):
  pred_5 = x_1(D) < y_2(D);
  converted_3 = (svuint32_t) x_1(D);
  result_4 = .EXTRACT_LAST_ACTIVE (pred_5, converted_3);
  return result_4;
}

/* { dg-final { scan-assembler-times {\tscvtf\ts[0-9]+, s[0-9]+} 2 } } */
/* { dg-final { scan-assembler-times {\tfcvtzs\tw[0-9]+, s[0-9]+} 2 } } */
/* { dg-final { scan-assembler-not {\tscvtf\tz[0-9]+\.s,} } } */
/* { dg-final { scan-assembler-not {\tfcvtzs\tz[0-9]+\.s,} } } */
