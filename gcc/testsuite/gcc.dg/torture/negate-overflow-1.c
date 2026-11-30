/* { dg-do run } */
/* PR tree-optimization/129147 */

__attribute__((noinline)) int f (unsigned long long a)
{
  long long t1 = a;
  if (t1 >= 0)  return 0;
  long long t = (long long) (a ? -a : a);
  return t > 0;
}

int main (void)
{
  if (f (1ULL << 63))
    __builtin_abort ();
  return 0;
}
