// { dg-do compile { target c++26 } }

template<typename T>
struct Z {};

struct S {
  static constexpr auto r = ^^Z;
};

template<typename T, auto R>
void
g ()
{
  template [: R :]<int> c0; // { dg-error "function or variable template|expected" }
  template [: T::r :]<int> c1;  // { dg-error "function or variable template|expected" }
}

void
f ()
{
  g<S, ^^Z>();
}
