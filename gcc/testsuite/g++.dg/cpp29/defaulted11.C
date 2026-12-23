// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

#include <compare>

struct A {
  int a;
  auto operator<=> (const A &) const = default;
  auto operator< (const A &) const = default;		// { dg-warning "deducing return type of 'auto A::operator<\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
  auto operator<= (const A &) const = default;		// { dg-warning "deducing return type of 'auto A::operator<=\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
  auto operator> (const A &) const = default;		// { dg-warning "deducing return type of 'auto A::operator>\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
  auto operator>= (const A &) const = default;		// { dg-warning "deducing return type of 'auto A::operator>=\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
};

struct B {
  int b;
  decltype(auto) operator<=> (const B &) const = default;
  decltype(auto) operator< (const B &) const = default;// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator<\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
  decltype(auto) operator<= (const B &) const = default;// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator<=\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
  decltype(auto) operator> (const B &) const = default;// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator>\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
  decltype(auto) operator>= (const B &) const = default;// { dg-warning "deducing return type of 'decltype\\\(auto\\\) B::operator>=\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
};

bool
foo ()
{
  bool (A::*lt) (const A &) const noexcept = &A::operator<;
  bool (A::*le) (const A &) const noexcept = &A::operator<=;
  bool (A::*gt) (const A &) const noexcept = &A::operator>;
  bool (A::*ge) (const A &) const noexcept = &A::operator>=;
  return A { 42 } <= A { 42 } && A { 42 } < A { 43 } && A { 43 } > A { 42 } && A { 42 } >= A { 42 };
}

bool
bar ()
{
  bool (B::*lt) (const B &) const noexcept = &B::operator<;
  bool (B::*le) (const B &) const noexcept = &B::operator<=;
  bool (B::*gt) (const B &) const noexcept = &B::operator>;
  bool (B::*ge) (const B &) const noexcept = &B::operator>=;
  return B { 42 } <= B { 42 } && B { 42 } < B { 43 } && B { 43 } > B { 42 } && B { 42 } >= B { 42 };
}
