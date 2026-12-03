/* { dg-do compile } */
/* { dg-options "-O3 -mlsx" } */
/* { dg-final { scan-assembler "f_u8_u16:.*vhaddw\\.hu\\.bu.*\\.size.*f_u8_u16" } } */
/* { dg-final { scan-assembler "f_u16_u32:.*vhaddw\\.wu\\.hu.*\\.size.*f_u16_u32" } } */
/* { dg-final { scan-assembler "f_u32_u64:.*vhaddw\\.du\\.wu.*\\.size.*f_u32_u64" } } */
/* { dg-final { scan-assembler "f_s8_s16:.*vhaddw\\.h\\.b.*\\.size.*f_s8_s16" } } */
/* { dg-final { scan-assembler "f_s16_s32:.*vhaddw\\.w\\.h.*\\.size.*f_s16_s32" } } */
/* { dg-final { scan-assembler "f_s32_s64:.*vhaddw\\.d\\.w.*\\.size.*f_s32_s64" } } */
/* { dg-final { scan-assembler "f_u8_u32:.*vhaddw\\.hu\\.bu.*vhaddw\\.wu\\.hu.*\\.size.*f_u8_u32" } } */
/* { dg-final { scan-assembler "f_u16_u64:.*vhaddw\\.wu\\.hu.*vhaddw\\.du\\.wu.*\\.size.*f_u16_u64" } } */
/* { dg-final { scan-assembler "f_s8_s32:.*vhaddw\\.h\\.b.*vhaddw\\.w\\.h.*\\.size.*f_s8_s32" } } */
/* { dg-final { scan-assembler "f_s16_s64:.*vhaddw\\.w\\.h.*vhaddw\\.d\\.w.*\\.size.*f_s16_s64" } } */
/* { dg-final { scan-assembler "f_u8_u64:.*vhaddw\\.hu\\.bu.*vhaddw\\.wu\\.hu.*vhaddw\\.du\\.wu.*\\.size.*f_u8_u64" } } */
/* { dg-final { scan-assembler "f_s8_s64:.*vhaddw\\.h\\.b.*vhaddw\\.w\\.h.*vhaddw\\.d\\.w.*\\.size.*f_s8_s64" } } */

#define N 1024

unsigned char b_u8[N];
unsigned short b_u16[N];
unsigned int b_u32[N];
signed char b_s8[N];
short b_s16[N];
int b_s32[N];

#define TEST(ACC, NAME, ARR)			\
  ACC out_##NAME[N];				\
  void f_##NAME (void)				\
  {						\
    ACC s = 0;					\
    int i;					\
    for (i = 0; i < N; i++)			\
      s += ARR[i];				\
    out_##NAME[0] = s;				\
  }

/* Half-width accumulator: one pairwise widening add.  */
TEST (unsigned short, u8_u16, b_u8)
TEST (unsigned int, u16_u32, b_u16)
TEST (unsigned long long, u32_u64, b_u32)
TEST (short, s8_s16, b_s8)
TEST (int, s16_s32, b_s16)
TEST (long long, s32_s64, b_s32)

/* Quarter-width accumulator: two consecutive widening adds.  */
TEST (unsigned int, u8_u32, b_u8)
TEST (unsigned long long, u16_u64, b_u16)
TEST (int, s8_s32, b_s8)
TEST (long long, s16_s64, b_s16)

/* Eighth-width accumulator: three consecutive widening adds.  */
TEST (unsigned long long, u8_u64, b_u8)
TEST (long long, s8_s64, b_s8)
