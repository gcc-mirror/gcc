/* { dg-do run } */
/* { dg-options "-O0" } */

typedef int v4si __attribute__ ((vector_size (16)));
typedef unsigned char v16qi __attribute__ ((vector_size (16)));

__attribute__((noipa)) v4si
f (v4si x)
{
  const v4si mask = { 4, 1, 2, 3 };
  return __builtin_shuffle (x, (v4si) { 0, 0, 0, 0 }, mask);
}

__attribute__((noipa)) v16qi
g (v16qi x)
{
  const v16qi mask = { 16, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 17 };
  return __builtin_shuffle (x, (v16qi) { 0 }, mask);
}

int
main (void)
{
  v4si x = { 1, 2, 3, 4 };
  v4si r = f (x);
  if (r[0] != 0 || r[1] != 2 || r[2] != 3 || r[3] != 4)
    __builtin_abort ();

  v16qi y;
  for (int i = 0; i < 16; i++)
    y[i] = i + 1;
  v16qi t = g (y);
  if (t[0] != 0 || t[15] != 0)
    __builtin_abort ();
  for (int i = 1; i < 15; i++)
    if (t[i] != i + 1)
      __builtin_abort ();
  return 0;
}
