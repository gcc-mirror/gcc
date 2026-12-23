// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do run { target c++20 } }
// { dg-options "" }

template <typename T>
struct A
{
  decltype (auto) operator= (const A &) = default;	// { dg-warning "deducing return type of 'decltype\\\(auto\\\) A<T>::operator=\\\(const A<T>\\\&\\\) \\\[with T = B\\\]' only available with" "" { target c++26_down } }
  using R = decltype (&A::operator=);
  T x;
};
struct B
{
  B &operator= (const B &) { ++c; return *this; }
  static int c;
};
int B::c;

int
main ()
{
  A<B> a, b;
  a = b;
  if (B::c != 1)
    __builtin_abort ();
}
