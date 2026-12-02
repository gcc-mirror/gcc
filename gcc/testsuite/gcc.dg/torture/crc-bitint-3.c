/* { dg-do run { target bitint } } */
/* { dg-options "-fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */
/* { dg-require-effective-target int32plus } */

typedef unsigned _BitInt(12) u12;
typedef unsigned _BitInt(24) u24;

__attribute__ ((noipa)) unsigned short
f1 (unsigned short crc)
{
  for (int i = 0; i < 8; i++)
    {
      u12 c = crc;
      if (c & 1)
	c = (c >> 1) ^ 0xA01;
      else
	c >>= 1;
      crc = c;
    }
  return crc;
}

__attribute__ ((noipa)) unsigned
f2 (unsigned crc, u24 d)
{
  for (int i = 0; i < 24; i++)
    {
      if ((crc ^ (unsigned) d) & 0x80000000u)
	crc = (crc << 1) ^ 0x04C11DB7;
      else
	crc <<= 1;
      d <<= 1;
    }
  return crc;
}

__attribute__ ((noipa, optimize (0))) unsigned short
ref1 (unsigned short crc)
{
  crc &= 0xFFF;
  for (int i = 0; i < 8; i++)
    crc = (crc & 1) ? (crc >> 1) ^ 0xA01 : crc >> 1;
  return crc;
}

__attribute__ ((noipa, optimize (0))) unsigned
ref2 (unsigned crc)
{
  for (int i = 0; i < 24; i++)
    crc = (crc & 0x80000000u) ? (crc << 1) ^ 0x04C11DB7 : crc << 1;
  return crc;
}

int
main (void)
{
  for (unsigned crc = 0; crc < 0x10000; crc += 0x123)
    if (f1 (crc) != ref1 (crc))
      __builtin_abort ();
  for (unsigned crc = 0; crc < 0x100000; crc += 0x1357)
    for (unsigned d = 0; d < 0x1000000; d += 0x12345)
      if (f2 (crc * 0x1001, d) != ref2 (crc * 0x1001))
	__builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "calculates CRC" "crc" } } */
