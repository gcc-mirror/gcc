/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vmmlaq_s32:
** smmla	v0\.4s, v1\.16b, v2\.16b
** ret
*/
TEST_TERNARY (vmmlaq_s32, int32x4_t, int32x4_t, int8x16_t, int8x16_t)

/*
** test_vmmlaq_u32:
** ummla	v0\.4s, v1\.16b, v2\.16b
** ret
*/
TEST_TERNARY (vmmlaq_u32, uint32x4_t, uint32x4_t, uint8x16_t, uint8x16_t)

/*
** test_vusmmlaq_s32:
** usmmla	v0\.4s, v1\.16b, v2\.16b
** ret
*/
TEST_TERNARY (vusmmlaq_s32, int32x4_t, int32x4_t, uint8x16_t, int8x16_t)
