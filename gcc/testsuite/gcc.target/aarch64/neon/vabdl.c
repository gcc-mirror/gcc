/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vabdl_u8:
** uabdl	v0\.8h, (v0\.8b, v1\.8b|v1\.8b, v0\.8b)
** ret
*/
TEST_BINARY (vabdl_u8, uint16x8_t, uint8x8_t, uint8x8_t)

/*
** test_vabdl_s8:
** sabdl	v0\.8h, (v0\.8b, v1\.8b|v1\.8b, v0\.8b)
** ret
*/
TEST_BINARY (vabdl_s8, int16x8_t, int8x8_t, int8x8_t)

/*
** test_vabdl_u16:
** uabdl	v0\.4s, (v0\.4h, v1\.4h|v1\.4h, v0\.4h)
** ret
*/
TEST_BINARY (vabdl_u16, uint32x4_t, uint16x4_t, uint16x4_t)

/*
** test_vabdl_s16:
** sabdl	v0\.4s, (v0\.4h, v1\.4h|v1\.4h, v0\.4h)
** ret
*/
TEST_BINARY (vabdl_s16, int32x4_t, int16x4_t, int16x4_t)

/*
** test_vabdl_u32:
** uabdl	v0\.2d, (v0\.2s, v1\.2s|v1\.2s, v0\.2s)
** ret
*/
TEST_BINARY (vabdl_u32, uint64x2_t, uint32x2_t, uint32x2_t)

/*
** test_vabdl_s32:
** sabdl	v0\.2d, (v0\.2s, v1\.2s|v1\.2s, v0\.2s)
** ret
*/
TEST_BINARY (vabdl_s32, int64x2_t, int32x2_t, int32x2_t)

/*
** test_vabdl_high_u8:
** uabdl2	v0\.8h, (v0\.16b, v1\.16b|v1\.16b, v0\.16b)
** ret
*/
TEST_BINARY (vabdl_high_u8, uint16x8_t, uint8x16_t, uint8x16_t)

/*
** test_vabdl_high_s8:
** sabdl2	v0\.8h, (v0\.16b, v1\.16b|v1\.16b, v0\.16b)
** ret
*/
TEST_BINARY (vabdl_high_s8, int16x8_t, int8x16_t, int8x16_t)

/*
** test_vabdl_high_u16:
** uabdl2	v0\.4s, (v0\.8h, v1\.8h|v1\.8h, v0\.8h)
** ret
*/
TEST_BINARY (vabdl_high_u16, uint32x4_t, uint16x8_t, uint16x8_t)

/*
** test_vabdl_high_s16:
** sabdl2	v0\.4s, (v0\.8h, v1\.8h|v1\.8h, v0\.8h)
** ret
*/
TEST_BINARY (vabdl_high_s16, int32x4_t, int16x8_t, int16x8_t)

/*
** test_vabdl_high_u32:
** uabdl2	v0\.2d, (v0\.4s, v1\.4s|v1\.4s, v0\.4s)
** ret
*/
TEST_BINARY (vabdl_high_u32, uint64x2_t, uint32x4_t, uint32x4_t)

/*
** test_vabdl_high_s32:
** sabdl2	v0\.2d, (v0\.4s, v1\.4s|v1\.4s, v0\.4s)
** ret
*/
TEST_BINARY (vabdl_high_s32, int64x2_t, int32x4_t, int32x4_t)
