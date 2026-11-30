/* { dg-do run } */

unsigned s;
int n = 10;

int main(void)
{
  unsigned short v = 1;
  int i;
  for (i = 0; i < n; i++) {
    s = v;
    if (s > 25)
      break;
    v--;
  }

  if (i != 2)
    __builtin_abort ();
  return 0;
}
