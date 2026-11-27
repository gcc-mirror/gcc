/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv_zvl1024b -mabi=lp64d" } */

unsigned long
foo (unsigned char *start, unsigned char *end)
{
  unsigned char *p;
  for (p = start; p < end; p += 16)
    {
      p[0] = 0xaa;
      p[1] = 0xaa;
      p[2] = 0xaa;
      p[3] = 0xaa;
      p[4] = 0xaa;
      p[5] = 0xaa;
      p[6] = 0xaa;
      p[7] = 0xaa;
      p[8] = 0xaa;
      p[9] = 0xaa;
      p[10] = 0xaa;
      p[11] = 0xaa;
      p[12] = 0xaa;
      p[13] = 0xaa;
      p[14] = 0xaa;
      p[15] = 0xaa;
    }
  return p - start;
}
