/* { dg-do run } */
/* { dg-options "-fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */
/* { dg-require-effective-target int32plus } */

__attribute__ ((noipa)) short
f (short crc, unsigned char d)
{
  crc ^= d;
  for (int i = 0; i < 8; i++)
    {
      int c = crc;
      if (c & 1)
	c = (c >> 1) ^ 0x2001;
      else
	c >>= 1;
      crc = c;
    }
  return crc;
}

__attribute__ ((noipa, optimize (0))) short
ref (short crc, unsigned char d)
{
  crc ^= d;
  for (int i = 0; i < 8; i++)
    {
      int c = crc;
      if (c & 1)
	c = (c >> 1) ^ 0x2001;
      else
	c >>= 1;
      crc = c;
    }
  return crc;
}

int
main (void)
{
  for (int crc = -32768; crc < 32768; crc += 0x123)
    for (unsigned d = 0; d < 256; d += 7)
      if (f (crc, d) != ref (crc, d))
	__builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "calculates CRC" "crc" } } */
