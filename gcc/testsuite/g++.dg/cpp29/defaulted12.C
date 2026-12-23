// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

#include <compare>

struct A {
  int a;
  auto operator<=> (const A &) const = default;
  auto &&operator< (const A &) const = default;		// { dg-warning "deducing return type of 'auto\\\&\\\& A::operator<\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'auto\\\&\\\& A::operator<\\\(const A\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  auto &&operator<= (const A &) const = default;	// { dg-warning "deducing return type of 'auto\\\&\\\& A::operator<=\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'auto\\\&\\\& A::operator<=\\\(const A\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  auto &&operator> (const A &) const = default;		// { dg-warning "deducing return type of 'auto\\\&\\\& A::operator>\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'auto\\\&\\\& A::operator>\\\(const A\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  auto &&operator>= (const A &) const = default;	// { dg-warning "deducing return type of 'auto\\\&\\\& A::operator>=\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'auto\\\&\\\& A::operator>=\\\(const A\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct B {
  int b;
  auto operator<=> (const B &) const = default;
  auto &operator< (const B &) const = default;		// { dg-warning "deducing return type of 'auto\\\& B::operator<\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'auto\\\& B::operator<\\\(const B\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  auto &operator<= (const B &) const = default;		// { dg-warning "deducing return type of 'auto\\\& B::operator<=\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'auto\\\& B::operator<=\\\(const B\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  auto &operator> (const B &) const = default;		// { dg-warning "deducing return type of 'auto\\\& B::operator>\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'auto\\\& B::operator>\\\(const B\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  auto &operator>= (const B &) const = default;		// { dg-warning "deducing return type of 'auto\\\& B::operator>=\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'auto\\\& B::operator>=\\\(const B\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct C {
  int c;
  auto operator<=> (const C &) const = default;
  const auto operator< (const C &) const = default;	// { dg-warning "deducing return type of 'const auto C::operator<\\\(const C\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'const auto C::operator<\\\(const C\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  const auto operator<= (const C &) const = default;	// { dg-warning "deducing return type of 'const auto C::operator<=\\\(const C\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'const auto C::operator<=\\\(const C\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  const auto operator> (const C &) const = default;	// { dg-warning "deducing return type of 'const auto C::operator>\\\(const C\\\&\\\) const' only available with" "" { target c++26_down } }
							// { dg-error "defaulted 'const auto C::operator>\\\(const C\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
  const auto operator>= (const C &) const = default;	// { dg-warning "deducing return type of 'const auto C::operator>=\\\(const C\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'const auto C::operator>=\\\(const C\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct D {
  int d;
  auto operator<=> (const D &) const = default;
  const bool operator< (const D &) const = default;	// { dg-error "defaulted 'const bool D::operator<\\\(const D\\\&\\\) const' must return 'bool'" }
  const bool operator<= (const D &) const = default;	// { dg-error "defaulted 'const bool D::operator<=\\\(const D\\\&\\\) const' must return 'bool'" }
  const bool operator> (const D &) const = default;	// { dg-error "defaulted 'const bool D::operator>\\\(const D\\\&\\\) const' must return 'bool'" }
  const bool operator>= (const D &) const = default;	// { dg-error "defaulted 'const bool D::operator>=\\\(const D\\\&\\\) const' must return 'bool'" }
};
template <class T> concept E = true;
template <class T> concept F = false;
struct G {
  int g;
  auto operator<=> (const G &) const = default;
  E auto operator< (const G &) const = default;		// { dg-warning "deducing return type of 'auto \\\[requires ::E<<placeholder>, >\\\] G::operator<\\\(const G\\\&\\\) const' only available with" "" { target c++26_down } }
  E auto operator<= (const G &) const = default;	// { dg-warning "deducing return type of 'auto \\\[requires ::E<<placeholder>, >\\\] G::operator<=\\\(const G\\\&\\\) const' only available with" "" { target c++26_down } }
  E auto operator> (const G &) const = default;		// { dg-warning "deducing return type of 'auto \\\[requires ::E<<placeholder>, >\\\] G::operator>\\\(const G\\\&\\\) const' only available with" "" { target c++26_down } }
  E auto operator>= (const G &) const = default;	// { dg-warning "deducing return type of 'auto \\\[requires ::E<<placeholder>, >\\\] G::operator>=\\\(const G\\\&\\\) const' only available with" "" { target c++26_down } }
};
struct H {
  int h;
  auto operator<=> (const H &) const = default;
  F auto operator< (const H &) const = default;		// { dg-error "deduced return type does not satisfy placeholder constraints" }
							// { dg-warning " deducing return type of 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator<\\\(const H\\\&\\\) const' only available with" "" { target c++26_down } .-1 }
							// { dg-error "defaulted 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator<\\\(const H\\\&\\\) const' must return 'bool'" "" { target c++26_down } .-2 }
  F auto operator<= (const H &) const = default;	// { dg-error "deduced return type does not satisfy placeholder constraints" }
							// { dg-warning " deducing return type of 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator<=\\\(const H\\\&\\\) const' only available with" "" { target c++26_down } .-1 }
							// { dg-error "defaulted 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator<=\\\(const H\\\&\\\) const' must return 'bool'" "" { target c++26_down } .-2 }
  F auto operator> (const H &) const = default;		// { dg-error "deduced return type does not satisfy placeholder constraints" }
							// { dg-warning " deducing return type of 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator>\\\(const H\\\&\\\) const' only available with" "" { target c++26_down } .-1 }
							// { dg-error "defaulted 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator>\\\(const H\\\&\\\) const' must return 'bool'" "" { target c++26_down } .-2 }
  F auto operator>= (const H &) const = default;	// { dg-error "deduced return type does not satisfy placeholder constraints" }
};							// { dg-warning " deducing return type of 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator>=\\\(const H\\\&\\\) const' only available with" "" { target c++26_down } .-1 }
							// { dg-error "defaulted 'auto \\\[requires ::F<<placeholder>, >\\\] H::operator>=\\\(const H\\\&\\\) const' must return 'bool'" "" { target c++26_down } .-2 }
template <typename T>
struct I {
  int i;
  auto operator<=> (const I &) const = default;
  T operator< (const I &) const = default;		// { dg-error "defaulted 'T I<T>::operator<\\\(const I<T>\\\&\\\) const' must return 'bool'" "" { target c++26_down } }
  T operator<= (const I &) const = default;		// { dg-error "defaulted 'T I<T>::operator<=\\\(const I<T>\\\&\\\) const' must return 'bool'" "" { target c++26_down } }
  T operator> (const I &) const = default;		// { dg-error "defaulted 'T I<T>::operator>\\\(const I<T>\\\&\\\) const' must return 'bool'" "" { target c++26_down } }
  T operator>= (const I &) const = default;		// { dg-error "defaulted 'T I<T>::operator>=\\\(const I<T>\\\&\\\) const' must return 'bool'" "" { target c++26_down } }
};
I <bool> i;
using J = bool;
struct K {
  int k;
  auto operator<=> (const K &) const = default;
  J operator< (const K &) const = default;
  J operator<= (const K &) const = default;
  J operator> (const K &) const = default;
  J operator>= (const K &) const = default;
};
using L = const bool;
struct M {
  int m;
  auto operator<=> (const M &) const = default;
  L operator< (const M &) const = default;		// { dg-error "defaulted 'L M::operator<\\\(const M\\\&\\\) const' must return 'bool'" }
  L operator<= (const M &) const = default;		// { dg-error "defaulted 'L M::operator<=\\\(const M\\\&\\\) const' must return 'bool'" }
  L operator> (const M &) const = default;		// { dg-error "defaulted 'L M::operator>\\\(const M\\\&\\\) const' must return 'bool'" }
  L operator>= (const M &) const = default;		// { dg-error "defaulted 'L M::operator>=\\\(const M\\\&\\\) const' must return 'bool'" }
};
struct N {
  int n;
  auto operator<=> (const N &) const = default;
  const J operator< (const N &) const = default;	// { dg-error "defaulted 'const J N::operator<\\\(const N\\\&\\\) const' must return 'bool'" }
  const J operator<= (const N &) const = default;	// { dg-error "defaulted 'const J N::operator<=\\\(const N\\\&\\\) const' must return 'bool'" }
  const J operator> (const N &) const = default;	// { dg-error "defaulted 'const J N::operator>\\\(const N\\\&\\\) const' must return 'bool'" }
  const J operator>= (const N &) const = default;	// { dg-error "defaulted 'const J N::operator>=\\\(const N\\\&\\\) const' must return 'bool'" }
};
