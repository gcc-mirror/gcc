/* { dg-add-options vect_hssr } */
/* { dg-do compile } */

// Check this doesnt ICE

int a;
char b[8];
int c() {
  unsigned d = 0;
  for (; d < a; ++d)
    if (b[d + 1])
      return 0;
}
