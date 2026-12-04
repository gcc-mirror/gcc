/* { dg-do compile } */

void f(unsigned *a, unsigned *b) {
  for (int i = 0; i < 1024; i++)
    a[i] = __builtin_bswap32(b[i]) >> 3;
}
