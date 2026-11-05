/* { dg-do compile } */
/* { dg-options "-O2" } */
/* { dg-final { scan-assembler "div32_8:.*srai\\.w.*srli\\.w.*add\\.w.*srai\\.w.*\\.size.*div32_8" } } */
/* { dg-final { scan-assembler "div64_4096:.*srai\\.d.*srli\\.d.*add\\.d.*srai\\.d.*\\.size.*div64_4096" } } */
/* { dg-final { scan-assembler "div32_2p30:.*srai\\.w.*srli\\.w.*add\\.w.*srai\\.w.*\\.size.*div32_2p30" } } */
/* { dg-final { scan-assembler "div64_2p62:.*srai\\.d.*srli\\.d.*add\\.d.*srai\\.d.*\\.size.*div64_2p62" } } */
/* { dg-final { scan-assembler-not "maskeqz|masknez" } } */

int
div32_8 (int x)
{
  return x / 8;
}

long
div64_4096 (long x)
{
  return x / 4096;
}

int
div32_2p30 (int x)
{
  return x / 1073741824;
}

long
div64_2p62 (long x)
{
  return x / 4611686018427387904L;
}
