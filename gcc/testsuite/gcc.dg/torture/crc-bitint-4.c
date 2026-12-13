/* PR tree-optimization/129388 */
/* { dg-do run { target bitint } } */
/* { dg-options "-std=c23 -fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */

typedef unsigned _BitInt(24) u24;
typedef unsigned _BitInt(48) u48;

#define F24 \
  { \
    crc ^= (u24) d << 16; \
    for (int i = 0; i < 8; i++) \
      if ((_BitInt(24)) crc < 0) \
	crc = (crc << 1) ^ 0x864CFB; \
      else \
	crc <<= 1; \
    return crc; \
  }
#define R24 \
  { \
    for (int i = 0; i < 8; i++) \
      { \
	if ((crc ^ d) & 1) \
	  crc = (crc >> 1) ^ 0xDF3261; \
	else \
	  crc >>= 1; \
	d >>= 1; \
      } \
    return crc; \
  }
#define F48 \
  { \
    crc ^= (u48) d << 32; \
    for (int i = 0; i < 16; i++) \
      if ((_BitInt(48)) crc < 0) \
	crc = (crc << 1) ^ 0x80000000001B; \
      else \
	crc <<= 1; \
    return crc; \
  }
#define R48 \
  { \
    for (int i = 0; i < 16; i++) \
      { \
	if ((crc ^ d) & 1) \
	  crc = (crc >> 1) ^ 0xD80000000001; \
	else \
	  crc >>= 1; \
	d >>= 1; \
      } \
    return crc; \
  }

#define REF __attribute__ ((noipa, optimize (0)))
__attribute__ ((noipa)) u24 f24 (u24 crc, unsigned char d) F24
REF u24 ref_f24 (u24 crc, unsigned char d) F24
__attribute__ ((noipa)) u24 r24 (u24 crc, unsigned char d) R24
REF u24 ref_r24 (u24 crc, unsigned char d) R24
__attribute__ ((noipa)) u48 f48 (u48 crc, unsigned short d) F48
REF u48 ref_f48 (u48 crc, unsigned short d) F48
__attribute__ ((noipa)) u48 r48 (u48 crc, unsigned short d) R48
REF u48 ref_r48 (u48 crc, unsigned short d) R48

int
main (void)
{
  for (unsigned i = 0; i < 0x1000; i++)
    {
      u48 c = 0x9E3779B97F4Auwb * i;
      unsigned short d = 0x9E37 * i + 0x55;
      if (f24 (c, d) != ref_f24 (c, d)
	  || r24 (c, d) != ref_r24 (c, d)
	  || f48 (c, d) != ref_f48 (c, d)
	  || r48 (c, d) != ref_r48 (c, d))
	__builtin_abort ();
    }
  return 0;
}

/* { dg-final { scan-tree-dump-times "calculates CRC!" 4 "crc" } } */
