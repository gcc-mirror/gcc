// PR target/129052
// { dg-do run { target { ! ia32 } } }
// { dg-require-effective-target fpic }
// { dg-require-effective-target tls_runtime }
// { dg-options "-O2 -fPIC -mtls-dialect=gnu -fno-reorder-blocks-and-partition" }

__thread int t1 = 10;
__thread int t2 = 20;

__attribute__((noipa)) void
throw_int ()
{
  throw 42;
}

__attribute__((noipa)) void
throw_double ()
{
  throw 3.5;
}

__attribute__((noipa)) void
add_both (int *p, int *q, int v)
{
  *p += v;
  *q += v * 2;
}

__attribute__((noipa)) int
foo (int which)
{
  try
    {
      if (which == 0)
	throw_int ();
      else
	throw_double ();
    }
  catch (int e)
    {
      add_both (&t1, &t2, e);
      return t1 + t2;
    }
  catch (double)
    {
      t1 += 1;
      t2 += 2;
      return t1 + t2;
    }
  return -1;
}

int
main ()
{
  if (foo (0) != 156)
    __builtin_abort ();
  if (foo (1) != 159)
    __builtin_abort ();
  return 0;
}
