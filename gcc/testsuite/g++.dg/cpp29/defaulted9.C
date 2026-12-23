// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

struct A {
  int a;
  auto operator== (const A &) const = default;		// { dg-warning "deducing return type of 'auto A::operator==\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
  auto operator!= (const A &) const = default;		// { dg-warning "deducing return type of 'auto A::operator\\\!=\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
};

struct B {
  int b;
  decltype(auto) operator== (const B &) const = default;// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator==\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
  decltype(auto) operator!= (const B &) const = default;// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator\\\!=\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
};

bool
foo ()
{
  bool (A::*eq) (const A &) const noexcept = &A::operator==;
  bool (A::*ne) (const A &) const noexcept = &A::operator!=;
  return A { 42 } == A { 42 } && A { 42 } != A { 43 };
}

bool
bar ()
{
  bool (B::*eq) (const B &) const noexcept = &B::operator==;
  bool (B::*ne) (const B &) const noexcept = &B::operator!=;
  return B { 42 } == B { 42 } && B { 42 } != B { 43 };
}
