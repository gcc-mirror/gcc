// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++29 } }

#include <compare>

struct A {
  int operator== (const A &) const = default;		// { dg-error "defaulted 'int A::operator==\\\(const A\\\&\\\) const' must return 'bool'" }
  int operator<=> (const A &) const = default;		// { dg-error "defaulted 'int A::operator<=>\\\(const A\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
};
template <typename T>
struct B {
  T operator== (const B &) const = default;
  T operator<=> (const B &) const = default;
};
template <typename T>
struct C {
  T operator== (const C &) const = default;		// { dg-error "defaulted 'T C<T>::operator==\\\(const C<T>\\\&\\\) const \\\[with T = int\\\]' must return 'bool'" }
  T operator<=> (const C &) const = default;		// { dg-error "defaulted 'T C<T>::operator<=>\\\(const C<T>\\\&\\\) const \\\[with T = int\\\]' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" }
};
C <int> c;
template <typename T>
struct D {
  friend T operator== (const D &, const D &) = default;	// { dg-error "defaulted 'T operator==\\\(const D<T>\\\&, const D<T>\\\&\\\) \\\[with T = int\\\]' must return 'bool'" }
  friend T operator<=> (const D &, const D &) = default; // { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'int'" }
};							// { dg-error "defaulted 'T operator<=>\\\(const D<T>\\\&, const D<T>\\\&\\\) \\\[with T = int\\\]' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target *-*-* } .-1 }
D <int> d;
auto e = d == d;
auto f = d < d;						 // { dg-error "use of deleted function 'constexpr int operator<=>\\\(const D<int>\\\&, const D<int>\\\&\\\)'" }
