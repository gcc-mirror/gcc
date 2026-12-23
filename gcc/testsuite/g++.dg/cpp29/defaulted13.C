// P2952R5 - Deduced return types for defaulted operator functions
// { dg-do compile { target c++20 } }
// { dg-options "" }

#include <compare>

template <typename T>
struct A {
  T a;
  auto operator<=> (const A &) const = default;
};

struct B {};
A <B> b;
static_assert (!std::three_way_comparable <A <B>>);

struct C { int operator<=>(C) const; };
A<C> c;
static_assert (!std::three_way_comparable <A <C>>);

template <typename T>
struct D {
  int d;
  T operator<=> (const D &) const = default;			// { dg-error "defaulted 'T D<T>::operator<=>\\\(const D<T>\\\&\\\) const \\\[with T = int\\\]' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } }
};
static_assert (std::three_way_comparable <D <std::strong_ordering>>);
static_assert (!std::three_way_comparable <D <int>>);

struct E { E (std::strong_ordering); };
struct F {
  E operator<=> (const F &) const = default;			// { dg-error "defaulted 'E F::operator<=>\\\(const F\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } }
};
auto f = F () <=> F ();

struct G {
  int g;							// { dg-error "three-way comparison of 'G::g' has type 'std::strong_ordering', which does not convert to 'int'" "" { target c++26_down } }
  int operator<=> (const G &) const = default;			// { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'int'" "" { target c++26_down } }
};								// { dg-error "defaulted 'int G::operator<=>\\\(const G\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } .-1 }
auto g = G () <=> G ();						// { dg-error "use of deleted function 'constexpr int G::operator<=>\\\(const G\\\&\\\) const'" "" { target c++26_down } }

struct H {
  struct I { auto operator== (const I &) const = default; } i;	// { dg-warning "deducing return type of 'auto H::I::operator==\\\(const H::I\\\&\\\) const' only available with" "" { target c++26_down } }
								// { dg-error "no match for 'operator<=>' in '\\\(\\\(const H\\\*\\\)this\\\)->H::i <=> <anonymous>.H::i' \\\(operand types are 'H::I' and 'H::I'\\\)" "" { target *-*-* } .-1 }
  auto *operator<=> (const H &) const = default;
};								// { dg-error "invalid 'static_cast' from type 'const std::strong_ordering' to type 'auto\\\*'" "" { target c++26_down } .-1 }
								// { dg-error "unable to deduce 'auto\\\*' from 'std::strong_ordering::equal'" "" { target c++29 } .-2 }
bool h = H() <=> H();						// { dg-error "use of deleted function 'constexpr auto\\\* H::operator<=>\\\(const H\\\&\\\) const'" }
bool i = H() == H();
using J = std::strong_ordering;
struct K {
  int k;
  J operator<=> (const K &) const = default;
};
struct L {
  int l;
  const J operator<=> (const L &) const = default;		// { dg-error "defaulted 'const J L::operator<=>\\\(const L\\\&\\\) const' must return 'std::partial_ordering', 'std::weak_ordering' or 'std::strong_ordering'" "" { target c++29 } }
};
