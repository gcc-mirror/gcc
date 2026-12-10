/* { dg-do compile } */
/* { dg-options "-Ofast -march=armv8.3-a+sve2p2 -mautovec-preference=sve-only" } */

enum codetype { DISTS };

int max_count;
short count[5];

int __attribute__ ((noipa))
f (enum codetype type, short lens, unsigned codes, int table, unsigned *bits,
   short work)
{
  unsigned int min;

  if (max_count == 0)
    {
      *bits = 1;
      return 0;
    }

  min = 1;
  for (; min < max_count; min++)
    if (count[min])
      break;

  *bits = min;
  return 0;
}

/* { dg-final { scan-assembler {\tfirstp\tx[0-9]+, p[0-9]+, p[0-9]+\.s} } } */
