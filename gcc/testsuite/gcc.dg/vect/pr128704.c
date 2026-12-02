/* PR tree-optimization/128704 */
/* { dg-do compile } */
/* { dg-additional-options "-O2" } */

/* Make sure we don't build nowrap assumptions for an inner loop.  */

char a[8];
void f(void) {
  for (int i = 0; i < 5; i++)
    for (unsigned char j = 0; j < 7; j++)
      a[(i + j) & 7] = 0;
}
