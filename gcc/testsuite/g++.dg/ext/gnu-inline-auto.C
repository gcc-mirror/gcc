// { dg-do compile { target c++14 } }

extern inline __attribute__((gnu_inline)) auto
foo ()
{
  return 1;
}

auto
foo ()
{
  return 1;	// { dg-bogus "conversion from 'int' to non-scalar type 'auto' requested" "" { xfail *-*-* } }
}
