/* { dg-do compile { target int128 } } */
/* { dg-options "-O1" } */

long a;
unsigned short b;
short f(short e)
{
  short d = 0;
  for (unsigned i = 0; a; i++)
    switch ((__int128)a) {
    case 1:
      d = 8;
    case 2:
      e = 0u < e;
    }
  unsigned h = b;
  return h << d | h >> (-d & 15);
}
