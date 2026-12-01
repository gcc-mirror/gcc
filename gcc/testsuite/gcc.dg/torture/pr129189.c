/* PR target/129189 */
/* { dg-do run } */

[[gnu::noipa]] float
f1 (float x)
{
  return -__builtin_copysignf (x, -1.0f);
}

[[gnu::noipa]] float
f2 (float x)
{
  return -__builtin_copysignf (x, -0.0f);
}

[[gnu::noipa]] double
d1 (double x)
{
  return -__builtin_copysign (x, -2.0);
}

[[gnu::noipa]] double
d2 (double x)
{
  return -__builtin_copysign (x, -0.0);
}

int
main ()
{
  if (f1 (3.5f) != 3.5f || f1 (-3.5f) != 3.5f
      || f2 (3.5f) != 3.5f || f2 (-3.5f) != 3.5f)
    __builtin_abort ();
  if (d1 (3.5) != 3.5 || d1 (-3.5) != 3.5
      || d2 (3.5) != 3.5 || d2 (-3.5) != 3.5)
    __builtin_abort ();
  return 0;
}
