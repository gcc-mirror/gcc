/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vhsub_u8:
** uhsub	v0\.8b, v0\.8b, v1\.8b
** ret
*/
TEST_UNIFORM_BINARY (vhsub_u8, uint8x8_t)

/*
** test_vhsub_s8:
** shsub	v0\.8b, v0\.8b, v1\.8b
** ret
*/
TEST_UNIFORM_BINARY (vhsub_s8, int8x8_t)

/*
** test_vhsub_u16:
** uhsub	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_UNIFORM_BINARY (vhsub_u16, uint16x4_t)

/*
** test_vhsub_s16:
** shsub	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_UNIFORM_BINARY (vhsub_s16, int16x4_t)

/*
** test_vhsub_u32:
** uhsub	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_UNIFORM_BINARY (vhsub_u32, uint32x2_t)

/*
** test_vhsub_s32:
** shsub	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_UNIFORM_BINARY (vhsub_s32, int32x2_t)

/*
** test_vhsubq_u8:
** uhsub	v0\.16b, v0\.16b, v1\.16b
** ret
*/
TEST_UNIFORM_BINARY (vhsubq_u8, uint8x16_t)

/*
** test_vhsubq_s8:
** shsub	v0\.16b, v0\.16b, v1\.16b
** ret
*/
TEST_UNIFORM_BINARY (vhsubq_s8, int8x16_t)

/*
** test_vhsubq_u16:
** uhsub	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_UNIFORM_BINARY (vhsubq_u16, uint16x8_t)

/*
** test_vhsubq_s16:
** shsub	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_UNIFORM_BINARY (vhsubq_s16, int16x8_t)

/*
** test_vhsubq_u32:
** uhsub	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_UNIFORM_BINARY (vhsubq_u32, uint32x4_t)

/*
** test_vhsubq_s32:
** shsub	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_UNIFORM_BINARY (vhsubq_s32, int32x4_t)
