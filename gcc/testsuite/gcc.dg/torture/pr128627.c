/* { dg-do run } */

void *malloc (__SIZE_TYPE__);

int n = 4;
int o[4];

int main ()
{
  int *p = malloc(sizeof (int) * 5);
  for (int i = 0; i < 5; i++)
    p[i] = i;
  for (int k = 0; k < n; k++)
    {
      ((float *)p)[k] = 0;
      o[k] = p[k + 1];
    }
  if (o[0] != 1)
    __builtin_abort ();
}
