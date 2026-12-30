// PR c++/84196
// { dg-do compile }
// { dg-options "-Wno-psabi" }

template <class T>
int
foo (T v __attribute__ ((vector_size (16))))
{
  return v[0] + v[1] + v[2] + v[3];
}

int
main ()
{
  return foo (42);	// { dg-error "cannot convert 'int' to '__vector\\\(4\\\) int'" }
}
