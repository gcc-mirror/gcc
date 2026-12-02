/* A shift done in a type four times as wide as its operand and truncated
   to twice the operand width becomes vwsll, which only uses the shift
   amount modulo twice the operand width.  The wide shift makes the
   result zero for amounts from that width up to the width of the wide
   type.  The functions below cover vector, scalar and immediate
   amounts with 8-bit and 16-bit operands.  */

#define N 64

/* D = (NARROW) ((WIDE) A << S), with NARROW twice as wide as A's type
   and WIDE four times as wide.  */
#define VV(NAME, NARROW, WIDE, T, TS)					\
  __attribute__ ((noipa)) void						\
  vv_##NAME (NARROW *d, T *a, TS *s, int n)				\
  {									\
    for (int i = 0; i < n; i++)						\
      d[i] = (NARROW) ((WIDE) a[i] << s[i]);				\
  }
#define VX(NAME, NARROW, WIDE, T)					\
  __attribute__ ((noipa)) void						\
  vx_##NAME (NARROW *d, T *a, int s, int n)				\
  {									\
    for (int i = 0; i < n; i++)						\
      d[i] = (NARROW) ((WIDE) a[i] << s);				\
  }
#define VI(NAME, NARROW, WIDE, T, C)					\
  __attribute__ ((noipa)) void						\
  vi_##NAME##_##C (NARROW *d, T *a, int n)				\
  {									\
    for (int i = 0; i < n; i++)						\
      d[i] = (NARROW) ((WIDE) a[i] << C);				\
  }

typedef unsigned char u8;
typedef unsigned short u16;
typedef unsigned int u32;
typedef unsigned long long u64;

VV (8_s32, u16, u32, u8, int)
VV (8_u8, u16, u32, u8, u8)
VV (16_s32, u32, u64, u16, int)
VV (16_u16, u32, u64, u16, u16)
VX (8, u16, u32, u8)
VX (16, u32, u64, u16)
VI (8, u16, u32, u8, 7)
VI (8, u16, u32, u8, 15)
VI (8, u16, u32, u8, 16)
VI (8, u16, u32, u8, 31)
VI (16, u32, u64, u16, 15)
VI (16, u32, u64, u16, 31)
VI (16, u32, u64, u16, 32)
VI (16, u32, u64, u16, 63)
