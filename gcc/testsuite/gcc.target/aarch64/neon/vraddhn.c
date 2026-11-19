/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vraddhn_u16:
** raddhn	v0\.8b, (v0\.8h, v1\.8h|v1\.8h, v0\.8h)
** ret
*/
TEST_BINARY (vraddhn_u16, uint8x8_t, uint16x8_t, uint16x8_t)

/*
** test_vraddhn_s16:
** raddhn	v0\.8b, (v0\.8h, v1\.8h|v1\.8h, v0\.8h)
** ret
*/
TEST_BINARY (vraddhn_s16, int8x8_t, int16x8_t, int16x8_t)

/*
** test_vraddhn_u32:
** raddhn	v0\.4h, (v0\.4s, v1\.4s|v1\.4s, v0\.4s)
** ret
*/
TEST_BINARY (vraddhn_u32, uint16x4_t, uint32x4_t, uint32x4_t)

/*
** test_vraddhn_s32:
** raddhn	v0\.4h, (v0\.4s, v1\.4s|v1\.4s, v0\.4s)
** ret
*/
TEST_BINARY (vraddhn_s32, int16x4_t, int32x4_t, int32x4_t)

/*
** test_vraddhn_u64:
** raddhn	v0\.2s, (v0\.2d, v1\.2d|v1\.2d, v0\.2d)
** ret
*/
TEST_BINARY (vraddhn_u64, uint32x2_t, uint64x2_t, uint64x2_t)

/*
** test_vraddhn_s64:
** raddhn	v0\.2s, (v0\.2d, v1\.2d|v1\.2d, v0\.2d)
** ret
*/
TEST_BINARY (vraddhn_s64, int32x2_t, int64x2_t, int64x2_t)

/*
** test_vraddhn_high_u16:
** raddhn2	v0\.16b, (v1\.8h, v2\.8h|v2\.8h, v1\.8h)
** ret
*/
TEST_TERNARY (vraddhn_high_u16, uint8x16_t, uint8x8_t, uint16x8_t, uint16x8_t)

/*
** test_vraddhn_high_s16:
** raddhn2	v0\.16b, (v1\.8h, v2\.8h|v2\.8h, v1\.8h)
** ret
*/
TEST_TERNARY (vraddhn_high_s16, int8x16_t, int8x8_t, int16x8_t, int16x8_t)

/*
** test_vraddhn_high_u32:
** raddhn2	v0\.8h, (v1\.4s, v2\.4s|v2\.4s, v1\.4s)
** ret
*/
TEST_TERNARY (vraddhn_high_u32, uint16x8_t, uint16x4_t, uint32x4_t, uint32x4_t)

/*
** test_vraddhn_high_s32:
** raddhn2	v0\.8h, (v1\.4s, v2\.4s|v2\.4s, v1\.4s)
** ret
*/
TEST_TERNARY (vraddhn_high_s32, int16x8_t, int16x4_t, int32x4_t, int32x4_t)

/*
** test_vraddhn_high_u64:
** raddhn2	v0\.4s, (v1\.2d, v2\.2d|v2\.2d, v1\.2d)
** ret
*/
TEST_TERNARY (vraddhn_high_u64, uint32x4_t, uint32x2_t, uint64x2_t, uint64x2_t)

/*
** test_vraddhn_high_s64:
** raddhn2	v0\.4s, (v1\.2d, v2\.2d|v2\.2d, v1\.2d)
** ret
*/
TEST_TERNARY (vraddhn_high_s64, int32x4_t, int32x2_t, int64x2_t, int64x2_t)
