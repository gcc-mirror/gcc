/* PR tree-optimization/129388 */
/* { dg-do compile { target int128 } } */
/* { dg-options "-std=c23" } */

struct s { unsigned __int128 c : 72; };

unsigned __int128
f1 (struct s *p, unsigned char data)
{
  p->c ^= (unsigned __int128) data << 64;
  for (int i = 0; i < 8; i++)
    {
      unsigned __int128 t = p->c;
      if ((p->c >> 71) != 0)
	t ^= 0x8000000000000811ULL;
      p->c = t << 1;
    }
  return p->c;
}

#if __BITINT_MAXWIDTH__ >= 72
typedef unsigned _BitInt(72) u72;

u72
f2 (u72 crc, unsigned char data)
{
  crc ^= (u72) data << 64;
  for (int i = 0; i < 8; i++)
    {
      u72 t = crc;
      if ((crc >> 71) != 0)
	t ^= 0x8000000000000811uwb;
      crc = t << 1;
    }
  return crc;
}
#endif
