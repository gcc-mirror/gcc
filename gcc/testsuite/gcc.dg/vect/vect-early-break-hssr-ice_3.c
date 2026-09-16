/* { dg-add-options vect_hssr } */
/* { dg-do compile } */

// Check this doesn't ICE

int c[3];
long *d;
int e, f, g;
void h() {
  for (;;) {
    for (int i = 0; i < g; i++)
      if (c[f + i] || d[e])
        break;
  }
}
