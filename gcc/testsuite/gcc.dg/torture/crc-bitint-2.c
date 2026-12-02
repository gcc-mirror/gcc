/* { dg-do run { target bitint } } */
/* { dg-options "-fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */
/* { dg-require-effective-target int32plus } */

typedef signed _BitInt(12) s12;

__attribute__ ((noipa)) unsigned short
f (unsigned short crc, unsigned char d)
{
  crc ^= (unsigned short) (d << 8);
  for (int i = 0; i < 8; i++)
    {
      s12 t = crc;
      int c = t;
      if (c & 0x8000)
	c = (c << 1) ^ 0x1021;
      else
	c <<= 1;
      crc = c;
    }
  return crc;
}

__attribute__ ((noipa, optimize (0))) unsigned short
ref (unsigned short crc, unsigned char d)
{
  crc ^= (unsigned short) (d << 8);
  for (int i = 0; i < 8; i++)
    {
      s12 t = crc;
      int c = t;
      if (c & 0x8000)
	c = (c << 1) ^ 0x1021;
      else
	c <<= 1;
      crc = c;
    }
  return crc;
}

int
main (void)
{
  for (unsigned crc = 0; crc < 0x10000; crc += 0x123)
    for (unsigned d = 0; d < 256; d += 7)
      if (f (crc, d) != ref (crc, d))
	__builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "calculates CRC" "crc" } } */
