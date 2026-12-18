/* { dg-do run } */

unsigned short a[256];
static int f(int n)
{
  short s = 1;
  for (int i = n; i; i--) {
    s = a[142];
    a[(signed char)(i * 175) + 128] = i;
  }
  return s;
}
int main ()
{
  if (f (86) != 82)
    __builtin_abort ();
  return 0;
}
