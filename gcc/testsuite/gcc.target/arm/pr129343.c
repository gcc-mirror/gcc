/* PR target/129343 */
/* { dg-do compile } */
/* { dg-options "-O1" } */

long long
f (long long y, long long z)
{
  unsigned char v = z & 3;
  return ((long long) v << 4) * (((y << 31) >> 31) != -1);
}
