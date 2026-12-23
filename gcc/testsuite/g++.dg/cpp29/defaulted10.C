// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

struct A {
  auto &&operator== (const A &) const = default;	// { dg-warning "deducing return type of 'auto\\\&\\\& A::operator==\\\(const A\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'auto\\\&\\\& A::operator==\\\(const A\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct B {
  auto &operator== (const B &) const = default;		// { dg-warning "deducing return type of 'auto\\\& B::operator==\\\(const B\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'auto\\\& B::operator==\\\(const B\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct C {
  bool operator== (const C &) const = default;
  auto &&operator!= (const C &) const = default;	// { dg-warning "deducing return type of 'auto\\\&\\\& C::operator\\\!=\\\(const C\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'auto\\\&\\\& C::operator\\\!=\\\(const C\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct D {
  bool operator== (const D &) const = default;
  auto &operator!= (const D &) const = default;		// { dg-warning "deducing return type of 'auto\\\& D::operator\\\!=\\\(const D\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'auto\\\& D::operator\\\!=\\\(const D\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct E {
  struct F {} f;					// { dg-warning "deducing return type of 'auto\\\* E::operator==\\\(const E\\\&\\\) const' only available with" "" { target c++26_down } .+1 }
  auto *operator== (const E&) const = default;		// { dg-error "unable to deduce 'auto\\\*' from 'true'" }
};							// { dg-error "defaulted 'auto\\\* E::operator==\\\(const E\\\&\\\) const' must return 'bool'" "" { target c++26_down } .-1 }
struct G {
  const auto operator== (const G &) const = default;	// { dg-warning "deducing return type of 'const auto G::operator==\\\(const G\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'const auto G::operator==\\\(const G\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct H {
  const bool operator== (const H &) const = default;	// { dg-error "defaulted 'const bool H::operator==\\\(const H\\\&\\\) const' must return 'bool'" }
};
struct I {
  bool operator== (const I &) const = default;
  const auto operator!= (const I &) const = default;	// { dg-warning "deducing return type of 'const auto I::operator\\\!=\\\(const I\\\&\\\) const' only available with" "" { target c++26_down } }
};							// { dg-error "defaulted 'const auto I::operator\\\!=\\\(const I\\\&\\\) const' must return 'bool'" "" { target *-*-* } .-1 }
struct J {
  bool operator== (const J &) const = default;
  const bool operator!= (const J &) const = default;	// { dg-error "defaulted 'const bool J::operator\\\!=\\\(const J\\\&\\\) const' must return 'bool'" }
};
template <class T> concept K = true;
template <class T> concept L = false;
struct M {
  K auto operator== (const M &) const = default;	// { dg-warning "deducing return type of 'auto \\\[requires ::K<<placeholder>, >\\\] M::operator==\\\(const M\\\&\\\) const' only available with" "" { target c++26_down } }
};
struct N {						// { dg-warning "deducing return type of 'auto \\\[requires ::L<<placeholder>, >\\\] N::operator==\\\(const N\\\&\\\) const' only available with" "" { target c++26_down } .+1 }
  L auto operator== (const N &) const = default;	// { dg-error "deduced return type does not satisfy placeholder constraints" }
};							// { dg-error "defaulted 'auto \\\[requires ::L<<placeholder>, >\\\] N::operator==\\\(const N\\\&\\\) const' must return 'bool'" "" { target c++26_down } .-1 }
template <typename T>
struct O {
  T operator== (const O &) const = default;		// { dg-error "defaulted 'T O<T>::operator==\\\(const O<T>\\\&\\\) const' must return 'bool'" "" { target c++26_down } }
};
O <bool> o;
using P = bool;
struct Q {
  P operator== (const Q &) const = default;
};
using R = const bool;
struct S {
  R operator== (const S &) const = default;		// { dg-error "defaulted 'R S::operator==\\\(const S\\\&\\\) const' must return 'bool'" }
};
struct T {
  const P operator== (const T &) const = default;	// { dg-error "defaulted 'const P T::operator==\\\(const T\\\&\\\) const' must return 'bool'" }
};
