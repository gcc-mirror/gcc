/* PR tree-optimization/129388 */
/* { dg-do run } */
/* { dg-options "-foptimize-crc -fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */

typedef unsigned __int24 u24;

#define FWD \
  { \
    crc ^= (u24) d << 16; \
    for (int i = 0; i < 8; i++) \
      if (crc & 0x800000) \
	crc = (crc << 1) ^ 0x864CFB; \
      else \
	crc <<= 1; \
    return crc; \
  }
#define REV \
  { \
    crc ^= d; \
    for (int i = 0; i < 8; i++) \
      if (crc & 1) \
	crc = (crc >> 1) ^ 0xDF3261; \
      else \
	crc >>= 1; \
    return crc; \
  }

#define REF __attribute__ ((noipa, optimize (0)))
__attribute__ ((noipa)) u24 fwd (u24 crc, unsigned char d) FWD
REF u24 ref_fwd (u24 crc, unsigned char d) FWD
__attribute__ ((noipa)) u24 rev (u24 crc, unsigned char d) REV
REF u24 ref_rev (u24 crc, unsigned char d) REV

int
main (void)
{
  for (unsigned i = 0; i < 0x100; i++)
    {
      u24 c = 0x9E3779ul * i + 0x123456;
      if (fwd (c, i) != ref_fwd (c, i) || rev (c, i) != ref_rev (c, i))
	__builtin_abort ();
    }
  return 0;
}

/* { dg-final { scan-tree-dump-times "calculates CRC!" 2 "crc" } } */
