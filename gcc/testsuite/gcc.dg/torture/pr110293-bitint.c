/* { dg-do run { target bitint } } */
/* { dg-additional-options "-std=c2y" } */

/* The PR110293 folds of x ==/!= (T)(x ==/!= C) for signed one-bit types.
   The conversion of true to such a type gives -1.  */

typedef signed _BitInt(1) S;

__attribute__((noipa)) int
f1 (S a)
{
  return a != (S) (a == -1);
}

__attribute__((noipa)) int
f2 (S a)
{
  return a == (S) (a == -1);
}

int
main ()
{
  if (f1 (-1) != 0 || f1 (0) != 0)
    __builtin_abort ();
  if (f2 (-1) != 1 || f2 (0) != 1)
    __builtin_abort ();
}
