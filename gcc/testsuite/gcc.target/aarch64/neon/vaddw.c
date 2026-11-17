/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vaddw_u8:
** uaddw	v0\.8h, v0\.8h, v1\.8b
** ret
*/
TEST_BINARY (vaddw_u8, uint16x8_t, uint16x8_t, uint8x8_t)

/*
** test_vaddw_s8:
** saddw	v0\.8h, v0\.8h, v1\.8b
** ret
*/
TEST_BINARY (vaddw_s8, int16x8_t, int16x8_t, int8x8_t)

/*
** test_vaddw_u16:
** uaddw	v0\.4s, v0\.4s, v1\.4h
** ret
*/
TEST_BINARY (vaddw_u16, uint32x4_t, uint32x4_t, uint16x4_t)

/*
** test_vaddw_s16:
** saddw	v0\.4s, v0\.4s, v1\.4h
** ret
*/
TEST_BINARY (vaddw_s16, int32x4_t, int32x4_t, int16x4_t)

/*
** test_vaddw_u32:
** uaddw	v0\.2d, v0\.2d, v1\.2s
** ret
*/
TEST_BINARY (vaddw_u32, uint64x2_t, uint64x2_t, uint32x2_t)

/*
** test_vaddw_s32:
** saddw	v0\.2d, v0\.2d, v1\.2s
** ret
*/
TEST_BINARY (vaddw_s32, int64x2_t, int64x2_t, int32x2_t)

/*
** test_vaddw_high_u8:
** uaddw2	v0\.8h, v0\.8h, v1\.16b
** ret
*/
TEST_BINARY (vaddw_high_u8, uint16x8_t, uint16x8_t, uint8x16_t)

/*
** test_vaddw_high_s8:
** saddw2	v0\.8h, v0\.8h, v1\.16b
** ret
*/
TEST_BINARY (vaddw_high_s8, int16x8_t, int16x8_t, int8x16_t)

/*
** test_vaddw_high_u16:
** uaddw2	v0\.4s, v0\.4s, v1\.8h
** ret
*/
TEST_BINARY (vaddw_high_u16, uint32x4_t, uint32x4_t, uint16x8_t)

/*
** test_vaddw_high_s16:
** saddw2	v0\.4s, v0\.4s, v1\.8h
** ret
*/
TEST_BINARY (vaddw_high_s16, int32x4_t, int32x4_t, int16x8_t)

/*
** test_vaddw_high_u32:
** uaddw2	v0\.2d, v0\.2d, v1\.4s
** ret
*/
TEST_BINARY (vaddw_high_u32, uint64x2_t, uint64x2_t, uint32x4_t)

/*
** test_vaddw_high_s32:
** saddw2	v0\.2d, v0\.2d, v1\.4s
** ret
*/
TEST_BINARY (vaddw_high_s32, int64x2_t, int64x2_t, int32x4_t)
