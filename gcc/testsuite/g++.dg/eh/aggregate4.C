// PR c++/125771
// Variant with an array member to exercise build_vec_init
// { dg-do run { target c++11 } }

int c, d;

int fail () { throw 0; }

struct C
{
  C () { ++c; }
  C (const C&) { ++c; }
  ~C () { ++d; }
};

struct B
{
  C a[2];
  int j;
};

struct A
{
  B b;
  int k;
};

int
main ()
{
  try
    {
      A a = {{{C(), C{}}, 0}, fail ()};
    }
  catch (...)
    {}
  if (c != 2 || d != 2)
    __builtin_abort ();
}
