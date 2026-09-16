/* { dg-add-options vect_hssr } */
/* { dg-do compile } */

// Check this doesn't ICE

int a, d, e, f, g;
int *b, *c;
void h() {
  int i, j = 0;
  for (; a; j++) {
    for (; g; g++)
      f = b[j];
    for (; i < e; i++)
      if (c[i])
        break;
    d = i;
  }
}
