/* { dg-do run } */
/* { dg-options "-fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */

__attribute__ ((noipa)) unsigned short
f (unsigned short crc, unsigned char data)
{
  int i = 8;
  while (1)
    {
      if ((crc ^ data) & 1)
	crc = (crc >> 1) ^ 0xA001;
      else
	crc >>= 1;
      if (--i == 0)
	return crc;
      data >>= 1;
    }
}

int
main (void)
{
  if (f (0x1234, 0x5a) != 0xec93)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "calculates CRC!" "crc" } } */
