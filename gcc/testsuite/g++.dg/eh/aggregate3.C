// PR c++/125771
// { dg-do run }

int c, d;

int
fail ()
{
  throw 0;
}

struct C
{
  C () { ++c; }
  C (const C&) { ++c; }
  ~C () { ++d; }
};

struct B
{
  C c;
  int j;
};

struct A
{
  B b;
  int i;
};

int
main ()
{
  try
    {
      A a = {{C(), 0}, fail ()};
    }
  catch (...)
    {}
  if (c != 1 || d != 1)
    __builtin_abort ();
}
