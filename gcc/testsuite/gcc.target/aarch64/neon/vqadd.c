/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqadd_u8:
** uqadd	v0\.8b, (v0\.8b, v1\.8b|v1\.8b, v0\.8b)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_u8, uint8x8_t)

/*
** test_vqadd_s8:
** sqadd	v0\.8b, (v0\.8b, v1\.8b|v1\.8b, v0\.8b)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_s8, int8x8_t)

/*
** test_vqadd_u16:
** uqadd	v0\.4h, (v0\.4h, v1\.4h|v1\.4h, v0\.4h)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_u16, uint16x4_t)

/*
** test_vqadd_s16:
** sqadd	v0\.4h, (v0\.4h, v1\.4h|v1\.4h, v0\.4h)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_s16, int16x4_t)

/*
** test_vqadd_u32:
** uqadd	v0\.2s, (v0\.2s, v1\.2s|v1\.2s, v0\.2s)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_u32, uint32x2_t)

/*
** test_vqadd_s32:
** sqadd	v0\.2s, (v0\.2s, v1\.2s|v1\.2s, v0\.2s)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_s32, int32x2_t)

/*
** test_vqadd_u64:
** uqadd	d0, (d0, d1|d1, d0)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_u64, uint64x1_t)

/*
** test_vqadd_s64:
** sqadd	d0, (d0, d1|d1, d0)
** ret
*/
TEST_UNIFORM_BINARY (vqadd_s64, int64x1_t)

/*
** test_vqaddq_u8:
** uqadd	v0\.16b, (v0\.16b, v1\.16b|v1\.16b, v0\.16b)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_u8, uint8x16_t)

/*
** test_vqaddq_s8:
** sqadd	v0\.16b, (v0\.16b, v1\.16b|v1\.16b, v0\.16b)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_s8, int8x16_t)

/*
** test_vqaddq_u16:
** uqadd	v0\.8h, (v0\.8h, v1\.8h|v1\.8h, v0\.8h)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_u16, uint16x8_t)

/*
** test_vqaddq_s16:
** sqadd	v0\.8h, (v0\.8h, v1\.8h|v1\.8h, v0\.8h)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_s16, int16x8_t)

/*
** test_vqaddq_u32:
** uqadd	v0\.4s, (v0\.4s, v1\.4s|v1\.4s, v0\.4s)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_u32, uint32x4_t)

/*
** test_vqaddq_s32:
** sqadd	v0\.4s, (v0\.4s, v1\.4s|v1\.4s, v0\.4s)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_s32, int32x4_t)

/*
** test_vqaddq_u64:
** uqadd	v0\.2d, (v0\.2d, v1\.2d|v1\.2d, v0\.2d)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_u64, uint64x2_t)

/*
** test_vqaddq_s64:
** sqadd	v0\.2d, (v0\.2d, v1\.2d|v1\.2d, v0\.2d)
** ret
*/
TEST_UNIFORM_BINARY (vqaddq_s64, int64x2_t)

/*
** test_vqaddb_u8:
** lsl	w([0-9]+), w0, 24
** adds	w([0-9]+), w\1, w1, lsl 24
** csinv	w([0-9]+), w\2, wzr, cc
** lsr	w0, w\3, 24
** ret
*/
TEST_UNIFORM_BINARY (vqaddb_u8, uint8_t)

/*
** test_vqaddb_s8:
** lsl	w([0-9]+), w[01], 24
** adds	w([0-9]+), w\1, w[01], lsl 24
** asr	w([0-9]+), w\1, 31
** eor	w([0-9]+), w\3, -2147483648
** csinv	w([0-9]+), w\2, w\4, vc
** asr	w0, w\5, 24
** ret
*/
TEST_UNIFORM_BINARY (vqaddb_s8, int8_t)

/*
** test_vqaddh_u16:
** lsl	w([0-9]+), w0, 16
** adds	w([0-9]+), w\1, w1, lsl 16
** csinv	w([0-9]+), w\2, wzr, cc
** lsr	w0, w\3, 16
** ret
*/
TEST_UNIFORM_BINARY (vqaddh_u16, uint16_t)

/*
** test_vqaddh_s16:
** lsl	w([0-9]+), w[01], 16
** adds	w([0-9]+), w\1, w[01], lsl 16
** asr	w([0-9]+), w\1, 31
** eor	w([0-9]+), w\3, -2147483648
** csinv	w([0-9]+), w\2, w\4, vc
** asr	w0, w\5, 16
** ret
*/
TEST_UNIFORM_BINARY (vqaddh_s16, int16_t)

/*
** test_vqadds_u32:
** adds	(w[0-9]+), (w0, w1|w1, w0)
** csinv	w0, \1, wzr, cc
** ret
*/
TEST_UNIFORM_BINARY (vqadds_u32, uint32_t)

/*
** test_vqadds_s32:
** fmov	(s[0-9]+), w[0-9]+
** fmov	(s[0-9]+), w[0-9]+
** sqadd	s([0-9]+), (\2, \1|\1, \2)
** fmov	w0, s\3
** ret
*/
TEST_UNIFORM_BINARY (vqadds_s32, int32_t)

/*
** test_vqaddd_u64:
** adds	(x[0-9]+), (x0, x1|x1, x0)
** csinv	x0, \1, xzr, cc
** ret
*/
TEST_UNIFORM_BINARY (vqaddd_u64, uint64_t)

/*
** test_vqaddd_s64:
** fmov	(d[0-9]+), x[0-9]+
** fmov	(d[0-9]+), x[0-9]+
** sqadd	d([0-9]+), (\2, \1|\1, \2)
** fmov	x0, d\3
** ret
*/
TEST_UNIFORM_BINARY (vqaddd_s64, int64_t)

/*
** test_vsqadd_u8:
** usqadd	v0\.8b, v1\.8b
** ret
*/
TEST_BINARY (vsqadd_u8, uint8x8_t, uint8x8_t, int8x8_t)

/*
** test_vsqadd_u16:
** usqadd	v0\.4h, v1\.4h
** ret
*/
TEST_BINARY (vsqadd_u16, uint16x4_t, uint16x4_t, int16x4_t)

/*
** test_vsqadd_u32:
** usqadd	v0\.2s, v1\.2s
** ret
*/
TEST_BINARY (vsqadd_u32, uint32x2_t, uint32x2_t, int32x2_t)

/*
** test_vsqadd_u64:
** usqadd	d0, d1
** ret
*/
TEST_BINARY (vsqadd_u64, uint64x1_t, uint64x1_t, int64x1_t)

/*
** test_vuqadd_s8:
** suqadd	v0\.8b, v1\.8b
** ret
*/
TEST_BINARY (vuqadd_s8, int8x8_t, int8x8_t, uint8x8_t)

/*
** test_vuqadd_s16:
** suqadd	v0\.4h, v1\.4h
** ret
*/
TEST_BINARY (vuqadd_s16, int16x4_t, int16x4_t, uint16x4_t)

/*
** test_vuqadd_s32:
** suqadd	v0\.2s, v1\.2s
** ret
*/
TEST_BINARY (vuqadd_s32, int32x2_t, int32x2_t, uint32x2_t)

/*
** test_vuqadd_s64:
** suqadd	d0, d1
** ret
*/
TEST_BINARY (vuqadd_s64, int64x1_t, int64x1_t, uint64x1_t)

/*
** test_vsqaddq_u8:
** usqadd	v0\.16b, v1\.16b
** ret
*/
TEST_BINARY (vsqaddq_u8, uint8x16_t, uint8x16_t, int8x16_t)

/*
** test_vsqaddq_u16:
** usqadd	v0\.8h, v1\.8h
** ret
*/
TEST_BINARY (vsqaddq_u16, uint16x8_t, uint16x8_t, int16x8_t)

/*
** test_vsqaddq_u32:
** usqadd	v0\.4s, v1\.4s
** ret
*/
TEST_BINARY (vsqaddq_u32, uint32x4_t, uint32x4_t, int32x4_t)

/*
** test_vsqaddq_u64:
** usqadd	v0\.2d, v1\.2d
** ret
*/
TEST_BINARY (vsqaddq_u64, uint64x2_t, uint64x2_t, int64x2_t)

/*
** test_vuqaddq_s8:
** suqadd	v0\.16b, v1\.16b
** ret
*/
TEST_BINARY (vuqaddq_s8, int8x16_t, int8x16_t, uint8x16_t)

/*
** test_vuqaddq_s16:
** suqadd	v0\.8h, v1\.8h
** ret
*/
TEST_BINARY (vuqaddq_s16, int16x8_t, int16x8_t, uint16x8_t)

/*
** test_vuqaddq_s32:
** suqadd	v0\.4s, v1\.4s
** ret
*/
TEST_BINARY (vuqaddq_s32, int32x4_t, int32x4_t, uint32x4_t)

/*
** test_vuqaddq_s64:
** suqadd	v0\.2d, v1\.2d
** ret
*/
TEST_BINARY (vuqaddq_s64, int64x2_t, int64x2_t, uint64x2_t)

/*
** test_vsqaddb_u8:
** dup	v[0-9]+\.8b, w[01]
** dup	v[0-9]+\.8b, w[01]
** usqadd	b[0-9]+, b[0-9]+
** umov	w0, v[0-9]+\.b\[0\]
** ret
*/
TEST_BINARY (vsqaddb_u8, uint8_t, uint8_t, int8_t)

/*
** test_vsqaddh_u16:
** dup	v[0-9]+\.4h, w[01]
** dup	v[0-9]+\.4h, w[01]
** usqadd	h[0-9]+, h[0-9]+
** umov	w0, v[0-9]+\.h\[0\]
** ret
*/
TEST_BINARY (vsqaddh_u16, uint16_t, uint16_t, int16_t)

/*
** test_vsqadds_u32:
** fmov	s[0-9]+, w[01]
** fmov	s[0-9]+, w[01]
** usqadd	s[0-9]+, s[0-9]+
** fmov	w0, s[0-9]+
** ret
*/
TEST_BINARY (vsqadds_u32, uint32_t, uint32_t, int32_t)

/*
** test_vsqaddd_u64:
** fmov	d[0-9]+, x[01]
** fmov	d[0-9]+, x[01]
** usqadd	d[0-9]+, d[0-9]+
** fmov	x0, d[0-9]+
** ret
*/
TEST_BINARY (vsqaddd_u64, uint64_t, uint64_t, int64_t)

/*
** test_vuqaddb_s8:
** dup	v[0-9]+\.8b, w[01]
** dup	v[0-9]+\.8b, w[01]
** suqadd	b[0-9]+, b[0-9]+
** umov	w0, v[0-9]+\.b\[0\]
** ret
*/
TEST_BINARY (vuqaddb_s8, int8_t, int8_t, uint8_t)

/*
** test_vuqaddh_s16:
** dup	v[0-9]+\.4h, w[01]
** dup	v[0-9]+\.4h, w[01]
** suqadd	h[0-9]+, h[0-9]+
** umov	w0, v[0-9]+\.h\[0\]
** ret
*/
TEST_BINARY (vuqaddh_s16, int16_t, int16_t, uint16_t)

/*
** test_vuqadds_s32:
** fmov	s[0-9]+, w[01]
** fmov	s[0-9]+, w[01]
** suqadd	s[0-9]+, s[0-9]+
** fmov	w0, s[0-9]+
** ret
*/
TEST_BINARY (vuqadds_s32, int32_t, int32_t, uint32_t)

/*
** test_vuqaddd_s64:
** fmov	d[0-9]+, x[01]
** fmov	d[0-9]+, x[01]
** suqadd	d[0-9]+, d[0-9]+
** fmov	x0, d[0-9]+
** ret
*/
TEST_BINARY (vuqaddd_s64, int64_t, int64_t, uint64_t)
