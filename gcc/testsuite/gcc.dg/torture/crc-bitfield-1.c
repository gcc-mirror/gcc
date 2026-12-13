/* PR tree-optimization/129388 */
/* { dg-do run } */
/* { dg-options "-fdump-tree-crc-details" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-O1" "-Os" "-flto" } } */
/* { dg-require-effective-target int32plus } */

struct s { unsigned c : 24; };

#define REV \
  { \
    for (int i = 0; i < 8; i++) \
      { \
	if ((p->c ^ d) & 1) \
	  p->c = (p->c >> 1) ^ 0xDF3261; \
	else \
	  p->c = p->c >> 1; \
	d >>= 1; \
      } \
  }

__attribute__ ((noipa)) void rev (struct s *p, unsigned char d) REV
__attribute__ ((noipa, optimize (0))) void ref_rev (struct s *p, unsigned char d) REV

int
main (void)
{
  for (unsigned i = 0; i < 0x1000; i++)
    {
      struct s a = { 0x9E3779 * i }, b = a;
      rev (&a, i);
      ref_rev (&b, i);
      if (a.c != b.c)
	__builtin_abort ();
    }
  return 0;
}

/* { dg-final { scan-tree-dump-times "calculates CRC!" 1 "crc" } } */
