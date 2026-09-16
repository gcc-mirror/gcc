/* { dg-add-options vect_hssr } */
/* { dg-do compile } */

// Check this doesnt ICE

char a;
int b, d;
char *c;
void
e ()
{
  int f;
  while (f < d && c + f && (&a)[f] == c[f])
    f++;
  if (f)
    b = d;
}
